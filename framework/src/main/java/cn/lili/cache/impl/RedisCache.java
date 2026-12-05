package cn.lili.cache.impl;

import cn.lili.cache.Cache;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.data.redis.connection.RedisConnection;
import org.springframework.data.redis.core.Cursor;
import org.springframework.data.redis.core.HyperLogLogOperations;
import org.springframework.data.redis.core.RedisTemplate;
import org.springframework.data.redis.core.ScanOptions;
import org.springframework.data.redis.core.ZSetOperations;
import org.springframework.data.redis.core.script.DefaultRedisScript;
import org.springframework.data.redis.serializer.GenericToStringSerializer;
import org.springframework.data.redis.serializer.RedisSerializer;
import org.springframework.data.redis.serializer.StringRedisSerializer;
import org.springframework.stereotype.Component;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import java.util.function.Consumer;

/**
 * redis 缓存实现
 * <p>
 * 关键生产保护规则：
 * <ul>
 *     <li>所有模糊遍历与批量删除均使用小批量 {@code SCAN}（每批 500）与分批 {@code UNLINK}，禁止使用阻塞全库的 {@code KEYS *} 或 {@code count(Long.MAX_VALUE)}。</li>
 *     <li>{@link #vagueDel(Object)} 禁止传入空串或纯通配符前缀，避免误删全库缓存。</li>
 *     <li>{@link #incr(String, long)} 使用 Lua 脚本原子执行 {@code INCR + EXPIRE}，兼容 {@code getAndIncrement()} 语义（首次返回 0）并自愈无 TTL 遗留键。</li>
 * </ul>
 *
 * @author Chopepr
 */
@Slf4j
@Component
@RequiredArgsConstructor
public class RedisCache implements Cache {

    /** 单次 SCAN 游标批量大小，避免大 count 退化为全库阻塞扫描 */
    static final long SCAN_BATCH_SIZE = 500L;

    /** 模糊删除单批 UNLINK 键数量上限，避免单次大集合阻塞 Redis 或撑爆应用内存 */
    static final int DELETE_BATCH_SIZE = 500;

    /**
     * 原子自增并设置过期时间的 Lua 脚本。
     * <p>
     * 业务规则：保持与历史 {@code RedisAtomicLong.getAndIncrement()} 一致的 0 起始返回值语义；
     * 当首次自增（{@code current == 1}）或历史遗留键无过期时间（{@code TTL == -1}）且 {@code liveTime > 0} 时设置过期时间，
     * 防止应用在自增与设过期之间崩溃导致永久死锁。
     */
    static final DefaultRedisScript<Long> INCR_AND_EXPIRE_SCRIPT = new DefaultRedisScript<>(
            "local current = redis.call('INCR', KEYS[1])\n"
                    + "local ttl = tonumber(ARGV[1])\n"
                    + "if ttl and ttl > 0 then\n"
                    + "    if current == 1 or redis.call('TTL', KEYS[1]) == -1 then\n"
                    + "        redis.call('EXPIRE', KEYS[1], ttl)\n"
                    + "    end\n"
                    + "end\n"
                    + "return current - 1",
            Long.class
    );

    /** Lua 脚本 Long 返回值序列化器 */
    private static final RedisSerializer<Long> LONG_RESULT_SERIALIZER = new GenericToStringSerializer<>(Long.class);

    /** Redis 模板 */
    private final RedisTemplate<Object, Object> redisTemplate;

    @Override
    public Object get(Object key) {
        return redisTemplate.opsForValue().get(key);
    }

    @Override
    public String getString(Object key) {
        try {
            return redisTemplate.opsForValue().get(key).toString();
        } catch (Exception e) {
            return null;
        }
    }

    @Override
    public List multiGet(Collection keys) {
        return redisTemplate.opsForValue().multiGet(keys);
    }

    @Override
    public void multiSet(Map map) {
        redisTemplate.opsForValue().multiSet(map);
    }

    @Override
    public void multiDel(Collection keys) {
        if (keys == null || keys.isEmpty()) {
            return;
        }
        redisTemplate.delete(keys);
    }

    @Override
    public void put(Object key, Object value) {
        redisTemplate.opsForValue().set(key, value);
    }

    @Override
    public void put(Object key, Object value, Long exp) {
        put(key, value, exp, TimeUnit.SECONDS);
    }

    @Override
    public void put(Object key, Object value, Long exp, TimeUnit timeUnit) {
        redisTemplate.opsForValue().set(key, value, exp, timeUnit);
    }

    @Override
    public Boolean remove(Object key) {
        return redisTemplate.delete(key);
    }

    /**
     * 按前缀模糊删除缓存键（使用小批量 SCAN + 分批 UNLINK，禁止空串或纯通配符前缀）。
     *
     * @param key 模糊删除前缀
     */
    @Override
    public void vagueDel(Object key) {
        if (isUnsafeVaguePrefix(key)) {
            throw new IllegalArgumentException("模糊删除前缀不能为空或仅包含通配符: " + key);
        }
        batchDeleteByPattern(key.toString().trim() + "*");
    }

    @Override
    public void clear() {
        batchDeleteByPattern("*");
    }

    @Override
    public void putHash(Object key, Object hashKey, Object hashValue) {
        redisTemplate.opsForHash().put(key, hashKey, hashValue);
    }

    @Override
    public void putAllHash(Object key, Map map) {
        redisTemplate.opsForHash().putAll(key, map);
    }

    @Override
    public Object getHash(Object key, Object hashKey) {
        return redisTemplate.opsForHash().get(key, hashKey);
    }

    @Override
    public Map<Object, Object> getHash(Object key) {
        return this.redisTemplate.opsForHash().entries(key);
    }

    @Override
    public boolean hasKey(Object key) {
        return this.redisTemplate.opsForValue().get(key) != null;
    }

    /**
     * 获取符合条件的key（基于小批量 SCAN 游标遍历）。
     *
     * @param pattern 表达式
     * @return 模糊匹配key
     */
    @Override
    public List<Object> keys(String pattern) {
        List<Object> keys = new ArrayList<>();
        this.scan(pattern, item -> {
            String key = new String(item, StandardCharsets.UTF_8);
            keys.add(key);
        });
        return keys;
    }

    /**
     * 获取符合条件的key（为避免生产阻塞，统一走非阻塞 SCAN 实现，不再调用 KEYS 命令）。
     *
     * @param pattern 表达式
     * @return 模糊匹配key
     */
    @Override
    public List<Object> keysBlock(String pattern) {
        return this.keys(pattern);
    }

    @Override
    public Long cumulative(Object key, Object value) {
        HyperLogLogOperations<Object, Object> operations = redisTemplate.opsForHyperLogLog();
        // add 方法对应 PFADD 命令
        return operations.add(key, value);
    }

    @Override
    public Long counter(Object key) {
        HyperLogLogOperations<Object, Object> operations = redisTemplate.opsForHyperLogLog();
        // size 方法对应 PFCOUNT 命令
        return operations.size(key);
    }

    @Override
    public List multiCounter(Collection keys) {
        if (keys == null) {
            return new ArrayList();
        }
        List<Long> result = new ArrayList<>();
        for (Object key : keys) {
            result.add(counter(key));
        }
        return result;
    }

    @Override
    public Long mergeCounter(Object... key) {
        HyperLogLogOperations<Object, Object> operations = redisTemplate.opsForHyperLogLog();
        // 计数器合并累加
        return operations.union(key[0], key);
    }

    /**
     * 原子自增并在首次写入（或遗留无 TTL 键）时设置过期时间。
     *
     * @param key      缓存键
     * @param liveTime 过期时间（秒），小于等于 0 时不设置过期时间
     * @return 自增前的旧值（与原 {@code getAndIncrement()} 语义保持一致，首次调用返回 0）
     */
    @Override
    public Long incr(String key, long liveTime) {
        Long previousValue = redisTemplate.execute(
                INCR_AND_EXPIRE_SCRIPT,
                StringRedisSerializer.UTF_8,
                LONG_RESULT_SERIALIZER,
                Collections.singletonList(key),
                String.valueOf(liveTime)
        );
        return previousValue == null ? 0L : previousValue;
    }

    @Override
    public Long incr(String key) {
        return incr(key, 0L);
    }

    /**
     * 使用Sorted Set记录keyword
     * zincrby命令，对于一个Sorted Set，存在的就把分数加x(x可自行设定)，不存在就创建一个分数为1的成员
     *
     * @param sortedSetName sortedSetName的Sorted Set不用预先创建，不存在会自动创建，存在则向里添加数据
     * @param keyword       关键词
     */
    @Override
    public void incrementScore(String sortedSetName, String keyword) {
        // 指向key名为KEY的zset元素
        redisTemplate.opsForZSet().incrementScore(sortedSetName, keyword, 1);
    }

    @Override
    public void incrementScore(String sortedSetName, String keyword, Integer score) {
        redisTemplate.opsForZSet().incrementScore(sortedSetName, keyword, score);
    }

    /**
     * zrevrange命令, 查询Sorted Set中指定范围的值
     * 返回的有序集合中，score大的在前面
     * zrevrange方法无需担心用于指定范围的start和end出现越界报错问题
     *
     * @param sortedSetName sortedSetName
     * @param start         查询范围开始位置
     * @param end           查询范围结束位置
     * @return 符合排序的集合
     */
    @Override
    public Set<ZSetOperations.TypedTuple<Object>> reverseRangeWithScores(String sortedSetName, Integer start, Integer end) {
        return this.redisTemplate.opsForZSet().reverseRangeWithScores(sortedSetName, start, end);
    }

    /**
     * zrevrange命令, 查询Sorted Set中指定范围的值
     * 返回的有序集合中，score大的在前面
     * zrevrange方法无需担心用于指定范围的start和end出现越界报错问题
     *
     * @param sortedSetName sortedSetName
     * @param count         获取数量
     * @return 符合排序的集合
     */
    @Override
    public Set<ZSetOperations.TypedTuple<Object>> reverseRangeWithScores(String sortedSetName, Integer count) {
        return this.redisTemplate.opsForZSet().reverseRangeWithScores(sortedSetName, 0, count);
    }

    /**
     * 向Zset里添加成员
     *
     * @param key   key值
     * @param score 分数，通常用于排序
     * @param value 值
     * @return 增加状态
     */
    @Override
    public boolean zAdd(String key, long score, String value) {
        return redisTemplate.opsForZSet().add(key, value, score);
    }

    /**
     * 获取 某key 下 某一分值区间的队列
     *
     * @param key  缓存key
     * @param from 开始时间
     * @param to   结束时间
     * @return 数据
     */
    @Override
    public Set<ZSetOperations.TypedTuple<Object>> zRangeByScore(String key, int from, long to) {
        return redisTemplate.opsForZSet().rangeByScoreWithScores(key, from, to);
    }

    /**
     * 移除 Zset队列值
     *
     * @param key   key值
     * @param value 删除的集合
     * @return 删除数量
     */
    @Override
    public Long zRemove(String key, String... value) {
        return redisTemplate.opsForZSet().remove(key, (Object[]) value);
    }

    /**
     * 基于小批量 SCAN 游标遍历符合模式的键，避免单次扫描阻塞 Redis 主线程。
     *
     * @param pattern  匹配表达式
     * @param consumer 对迭代到的键字节数组执行的消费回调
     */
    private void scan(String pattern, Consumer<byte[]> consumer) {
        this.redisTemplate.execute((RedisConnection connection) -> {
            try (Cursor<byte[]> cursor =
                         connection.keyCommands().scan(ScanOptions.scanOptions()
                                 .count(SCAN_BATCH_SIZE)
                                 .match(pattern).build())) {
                cursor.forEachRemaining(consumer);
                return null;
            } catch (Exception e) {
                log.error("Redis scan 异常, pattern={}", pattern, e);
                throw new RuntimeException(e);
            }
        });
    }

    /**
     * 按模式边扫描边分批异步释放（UNLINK）匹配的键，控制内存占用并降低 Redis 阻塞风险。
     *
     * @param pattern 匹配表达式
     */
    private void batchDeleteByPattern(String pattern) {
        List<Object> batch = new ArrayList<>(DELETE_BATCH_SIZE);
        this.scan(pattern, item -> {
            batch.add(new String(item, StandardCharsets.UTF_8));
            if (batch.size() >= DELETE_BATCH_SIZE) {
                redisTemplate.unlink(new ArrayList<>(batch));
                batch.clear();
            }
        });
        if (!batch.isEmpty()) {
            redisTemplate.unlink(batch);
        }
    }

    /**
     * 判断模糊删除前缀是否不安全（null、空白或仅包含通配符 {@code *} / {@code ?}）。
     *
     * @param key 模糊删除前缀
     * @return 不安全返回 {@code true}，否则返回 {@code false}
     */
    private boolean isUnsafeVaguePrefix(Object key) {
        if (key == null) {
            return true;
        }
        String text = key.toString().trim();
        if (text.isEmpty()) {
            return true;
        }
        for (int i = 0; i < text.length(); i++) {
            char ch = text.charAt(i);
            if (ch != '*' && ch != '?') {
                return false;
            }
        }
        return true;
    }
}
