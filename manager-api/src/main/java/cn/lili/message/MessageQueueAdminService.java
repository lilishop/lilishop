package cn.lili.message;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.message.dto.DeadLetterBatchReplayDTO;
import cn.lili.message.vo.DeadLetterMessageVO;
import cn.lili.message.vo.DeadLetterPageVO;
import cn.lili.message.vo.DeadLetterReplayResultVO;
import cn.lili.message.vo.MessageQueueOverviewVO;
import cn.lili.message.vo.MessageQueueOverviewVO.StreamQueueStatsVO;
import com.alibaba.fastjson2.JSON;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import org.springframework.data.redis.connection.stream.PendingMessagesSummary;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.script.DefaultRedisScript;
import org.springframework.stereotype.Service;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;

/**
 * 异步消息队列运行观测与死信重放运维服务。
 * <p>关键幂等与并发规则：
 * <ul>
 *     <li>单条与批量重放统一通过 Redis Lua 脚本原子执行「按 {@code messageId} 查找 → {@code LREM} 精确移除 →
 *     重置 {@code retryCount=0} / 递增 {@code replayCount} → {@code XADD} 投回原业务 Stream」，杜绝并发点击导致的重复重放；</li>
 *     <li>直接兼容现有 {@code lili:mq:failed} List 结构与旧版无 {@code lastError}/{@code failedAt} 的历史死信 JSON，无需数据库迁移。</li>
 * </ul>
 *
 * @author Bulbasaur
 * @since 2026-12-07
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class MessageQueueAdminService {

    /** 单次批量重放最大条数上限 */
    public static final int MAX_BATCH_REPLAY_LIMIT = 100;

    /** 单页死信查询最大条数上限 */
    private static final int MAX_PAGE_SIZE = 100;

    /** 死信详情中展示的业务负载预览最大字符数 */
    private static final int MAX_BODY_PREVIEW_LENGTH = 2_000;

    /**
     * 原子重放指定 messageId 的死信消息 Lua 脚本：
     * 返回 1 表示重放成功，0 表示未找到（可能已被重放或删除），-1 表示消息缺少合法 topic。
     */
    static final DefaultRedisScript<Long> REPLAY_BY_ID_SCRIPT = new DefaultRedisScript<>(
            "local items = redis.call('LRANGE', KEYS[1], 0, -1)\n"
                    + "for _, raw in ipairs(items) do\n"
                    + "  local ok, obj = pcall(cjson.decode, raw)\n"
                    + "  if ok and type(obj) == 'table' and obj.messageId == ARGV[1] then\n"
                    + "    if not obj.topic or obj.topic == '' then\n"
                    + "      return -1\n"
                    + "    end\n"
                    + "    if redis.call('LREM', KEYS[1], 1, raw) == 1 then\n"
                    + "      obj.retryCount = 0\n"
                    + "      obj.replayCount = (tonumber(obj.replayCount) or 0) + 1\n"
                    + "      obj.lastError = nil\n"
                    + "      obj.failedAt = nil\n"
                    + "      local reencoded = cjson.encode(obj)\n"
                    + "      redis.call('XADD', ARGV[2] .. obj.topic, 'MAXLEN', '~', tonumber(ARGV[3]), '*', ARGV[4], reencoded)\n"
                    + "      return 1\n"
                    + "    end\n"
                    + "    return 0\n"
                    + "  end\n"
                    + "end\n"
                    + "return 0",
            Long.class
    );

    /**
     * 原子删除指定 messageId 的死信消息 Lua 脚本：返回 1 表示已删除，0 表示未找到。
     */
    static final DefaultRedisScript<Long> DELETE_BY_ID_SCRIPT = new DefaultRedisScript<>(
            "local items = redis.call('LRANGE', KEYS[1], 0, -1)\n"
                    + "for _, raw in ipairs(items) do\n"
                    + "  local ok, obj = pcall(cjson.decode, raw)\n"
                    + "  if ok and type(obj) == 'table' and obj.messageId == ARGV[1] then\n"
                    + "    return redis.call('LREM', KEYS[1], 1, raw)\n"
                    + "  end\n"
                    + "end\n"
                    + "return 0",
            Long.class
    );

    /** Redis 字符串操作模板 */
    private final StringRedisTemplate stringRedisTemplate;

    /** 消息主题配置 */
    private final MessageTopicProperties properties;

    /** 消息发送模板（用于读取发送端待补偿数与手动补发） */
    private final LiliMessageTemplate liliMessageTemplate;

    /**
     * 汇总全部业务 Stream 队列长度、Pending 未确认数、延时队列数、死信数与当前实例发送端待补偿指标。
     *
     * @return 消息队列运行概览
     */
    public MessageQueueOverviewVO overview() {
        List<String> topics = collectConfiguredTopics();
        List<StreamQueueStatsVO> streamStats = new ArrayList<>(topics.size());
        for (String topic : topics) {
            String streamKey = LiliMessageTemplate.STREAM_PREFIX + topic;
            streamStats.add(StreamQueueStatsVO.builder()
                    .topic(topic)
                    .streamKey(streamKey)
                    .length(readStreamLength(streamKey))
                    .pendingCount(readPendingCount(streamKey))
                    .build());
        }
        Long delayed = stringRedisTemplate.opsForZSet().zCard(LiliMessageTemplate.DELAY_KEY);
        Long deadLetters = stringRedisTemplate.opsForList().size(LiliMessageTemplate.FAILED_KEY);
        return MessageQueueOverviewVO.builder()
                .streams(streamStats)
                .delayedCount(delayed == null ? 0L : delayed)
                .deadLetterCount(deadLetters == null ? 0L : deadLetters)
                .pendingCompensationCount(liliMessageTemplate.getPendingCompensationCount())
                .droppedCompensationCount(liliMessageTemplate.getDroppedCompensationCount())
                .build();
    }

    /**
     * 分页查询死信队列明细，支持按业务主题精确过滤。
     *
     * @param pageNumber 页码（从 1 开始，小于 1 自动修正为 1）
     * @param pageSize   每页条数（限制在 1-100，默认 20）
     * @param topic      可选业务主题过滤条件
     * @return 死信分页视图
     */
    public DeadLetterPageVO pageDeadLetters(int pageNumber, int pageSize, String topic) {
        int safePage = Math.max(1, pageNumber);
        int safeSize = Math.min(MAX_PAGE_SIZE, Math.max(1, pageSize));
        String normalizedTopic = StringUtils.trimToNull(topic);

        if (normalizedTopic == null) {
            Long totalSize = stringRedisTemplate.opsForList().size(LiliMessageTemplate.FAILED_KEY);
            long total = totalSize == null ? 0L : totalSize;
            long start = (long) (safePage - 1) * safeSize;
            if (total == 0 || start >= total) {
                return DeadLetterPageVO.builder()
                        .total(total)
                        .pageNumber(safePage)
                        .pageSize(safeSize)
                        .records(Collections.emptyList())
                        .build();
            }
            long end = start + safeSize - 1;
            List<String> rawItems = stringRedisTemplate.opsForList().range(LiliMessageTemplate.FAILED_KEY, start, end);
            List<DeadLetterMessageVO> records = rawItems == null
                    ? Collections.emptyList()
                    : rawItems.stream().map(this::toDeadLetterVO).toList();
            return DeadLetterPageVO.builder()
                    .total(total)
                    .pageNumber(safePage)
                    .pageSize(safeSize)
                    .records(records)
                    .build();
        }

        List<String> allRaw = stringRedisTemplate.opsForList()
                .range(LiliMessageTemplate.FAILED_KEY, 0, RedisQueueConsumer.MAX_FAILED_QUEUE_SIZE - 1);
        if (allRaw == null || allRaw.isEmpty()) {
            return DeadLetterPageVO.builder()
                    .total(0L)
                    .pageNumber(safePage)
                    .pageSize(safeSize)
                    .records(Collections.emptyList())
                    .build();
        }
        List<DeadLetterMessageVO> matched = allRaw.stream()
                .map(this::toDeadLetterVO)
                .filter(vo -> normalizedTopic.equals(vo.getTopic()))
                .toList();
        int fromIndex = (safePage - 1) * safeSize;
        List<DeadLetterMessageVO> pageRecords = fromIndex >= matched.size()
                ? Collections.emptyList()
                : matched.subList(fromIndex, Math.min(fromIndex + safeSize, matched.size()));
        return DeadLetterPageVO.builder()
                .total(matched.size())
                .pageNumber(safePage)
                .pageSize(safeSize)
                .records(pageRecords)
                .build();
    }

    /**
     * 按 messageId 原子重放单条死信消息回原业务 Stream。
     *
     * @param messageId 消息唯一标识
     * @return {@code true} 表示重放成功；{@code false} 表示死信队列中未找到该消息
     * @throws ServiceException 当 messageId 为空或消息缺少合法 topic 时抛出
     */
    public boolean replayById(String messageId) {
        String id = StringUtils.trimToNull(messageId);
        if (id == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "messageId 不能为空");
        }
        long code = executeReplayScript(id);
        if (code == -1L) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "该死信消息缺少合法 topic，无法重放");
        }
        boolean replayed = code > 0L;
        if (replayed) {
            log.info("管理员已原子重放死信消息 messageId={}", id);
        }
        return replayed;
    }

    /**
     * 批量重放死信消息（优先按 {@code messageIds}，否则按 {@code topic} 取前 {@code limit} 条），单次最多 100 条。
     *
     * @param dto 批量重放参数
     * @return 批量重放明细统计
     * @throws ServiceException 当 messageIds 与 topic 均为空时抛出
     */
    public DeadLetterReplayResultVO replayBatch(DeadLetterBatchReplayDTO dto) {
        if (dto == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "批量重放参数不能为空");
        }
        List<String> targetIds = resolveBatchTargetIds(dto);
        if (targetIds.isEmpty()) {
            return DeadLetterReplayResultVO.builder()
                    .requested(0)
                    .replayed(0)
                    .notFound(0)
                    .invalid(0)
                    .replayedIds(Collections.emptyList())
                    .skippedIds(Collections.emptyList())
                    .build();
        }
        List<String> replayedIds = new ArrayList<>();
        List<String> skippedIds = new ArrayList<>();
        int notFound = 0;
        int invalid = 0;
        for (String id : targetIds) {
            long code = executeReplayScript(id);
            if (code > 0L) {
                replayedIds.add(id);
            } else if (code == -1L) {
                invalid++;
                skippedIds.add(id);
            } else {
                notFound++;
                skippedIds.add(id);
            }
        }
        log.info("管理员批量重放死信完成 requested={}, replayed={}, notFound={}, invalid={}",
                targetIds.size(), replayedIds.size(), notFound, invalid);
        return DeadLetterReplayResultVO.builder()
                .requested(targetIds.size())
                .replayed(replayedIds.size())
                .notFound(notFound)
                .invalid(invalid)
                .replayedIds(replayedIds)
                .skippedIds(skippedIds)
                .build();
    }

    /**
     * 按 messageId 原子删除单条已人工处理的死信消息。
     *
     * @param messageId 消息唯一标识
     * @return 是否成功删除
     * @throws ServiceException 当 messageId 为空时抛出
     */
    public boolean deleteById(String messageId) {
        String id = StringUtils.trimToNull(messageId);
        if (id == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "messageId 不能为空");
        }
        Long removed = stringRedisTemplate.execute(
                DELETE_BY_ID_SCRIPT,
                Collections.singletonList(LiliMessageTemplate.FAILED_KEY),
                id
        );
        boolean deleted = removed != null && removed > 0L;
        if (deleted) {
            log.info("管理员已删除死信消息 messageId={}", id);
        }
        return deleted;
    }

    /**
     * 清空整个死信队列并返回清空前的消息条数。
     *
     * @return 清空前的死信条数
     */
    public long clearAllDeadLetters() {
        Long before = stringRedisTemplate.opsForList().size(LiliMessageTemplate.FAILED_KEY);
        long count = before == null ? 0L : before;
        stringRedisTemplate.delete(LiliMessageTemplate.FAILED_KEY);
        log.warn("管理员已清空死信队列，移除条数={}", count);
        return count;
    }

    /**
     * 手动触发当前实例发送端待补偿消息队列的立即补发。
     *
     * @return 本次成功补发回 Redis 的消息条数
     */
    public int flushPendingCompensations() {
        return liliMessageTemplate.flushCompensationQueue();
    }

    /**
     * 执行单条死信原子重放 Lua 脚本。
     *
     * @param messageId 消息唯一标识
     * @return 脚本返回码（1 成功、0 未找到、-1 缺少合法 topic）
     */
    private long executeReplayScript(String messageId) {
        Long result = stringRedisTemplate.execute(
                REPLAY_BY_ID_SCRIPT,
                Collections.singletonList(LiliMessageTemplate.FAILED_KEY),
                messageId,
                LiliMessageTemplate.STREAM_PREFIX,
                String.valueOf(LiliMessageTemplate.MAX_STREAM_LENGTH),
                LiliMessageTemplate.PAYLOAD_FIELD
        );
        return result == null ? 0L : result;
    }

    /**
     * 解析批量重放的目标消息 ID 集合（去重并限制上限 100 条）。
     *
     * @param dto 批量重放参数
     * @return 待重放消息 ID 列表
     */
    private List<String> resolveBatchTargetIds(DeadLetterBatchReplayDTO dto) {
        if (dto.getMessageIds() != null && !dto.getMessageIds().isEmpty()) {
            Set<String> unique = new LinkedHashSet<>();
            for (String rawId : dto.getMessageIds()) {
                String trimmed = StringUtils.trimToNull(rawId);
                if (trimmed != null) {
                    unique.add(trimmed);
                    if (unique.size() >= MAX_BATCH_REPLAY_LIMIT) {
                        break;
                    }
                }
            }
            if (unique.isEmpty()) {
                throw new ServiceException(ResultCode.PARAMS_ERROR, "请至少提供一个有效的 messageId 或 topic");
            }
            return new ArrayList<>(unique);
        }

        String topic = StringUtils.trimToNull(dto.getTopic());
        if (topic == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "messageIds 与 topic 不能同时为空");
        }
        int limit = dto.getLimit() == null ? 50 : Math.min(MAX_BATCH_REPLAY_LIMIT, Math.max(1, dto.getLimit()));
        return extractMatchingIdsByTopic(topic, limit);
    }

    /**
     * 从死信队列中提取指定主题下的前 N 条有效消息 ID。
     *
     * @param topic 业务主题名称
     * @param limit 最大提取条数
     * @return 匹配的消息 ID 列表
     */
    private List<String> extractMatchingIdsByTopic(String topic, int limit) {
        List<String> allRaw = stringRedisTemplate.opsForList()
                .range(LiliMessageTemplate.FAILED_KEY, 0, RedisQueueConsumer.MAX_FAILED_QUEUE_SIZE - 1);
        if (allRaw == null || allRaw.isEmpty()) {
            return Collections.emptyList();
        }
        List<String> matched = new ArrayList<>();
        for (String raw : allRaw) {
            DeadLetterMessageVO vo = toDeadLetterVO(raw);
            if (vo.isRawValid() && topic.equals(vo.getTopic()) && StringUtils.isNotBlank(vo.getMessageId())) {
                matched.add(vo.getMessageId());
                if (matched.size() >= limit) {
                    break;
                }
            }
        }
        return matched;
    }

    /**
     * 汇总所有已配置的业务消息主题（按固定顺序去重）。
     *
     * @return 主题名列表
     */
    private List<String> collectConfiguredTopics() {
        Set<String> topics = new LinkedHashSet<>();
        addIfPresent(topics, properties.getGoodsTopic());
        addIfPresent(topics, properties.getOrderTopic());
        addIfPresent(topics, properties.getMemberTopic());
        addIfPresent(topics, properties.getStoreTopic());
        addIfPresent(topics, properties.getAfterSaleTopic());
        addIfPresent(topics, properties.getNoticeTopic());
        addIfPresent(topics, properties.getPromotionTopic());
        addIfPresent(topics, properties.getStockFlowTopic());
        return new ArrayList<>(topics);
    }

    /**
     * 若主题非空白则加入集合。
     *
     * @param topics 目标集合
     * @param topic  主题名
     */
    private void addIfPresent(Set<String> topics, String topic) {
        if (StringUtils.isNotBlank(topic)) {
            topics.add(topic.trim());
        }
    }

    /**
     * 安全读取指定 Stream 当前长度，键不存在或异常时返回 0。
     *
     * @param streamKey Stream Key
     * @return Stream 长度
     */
    private long readStreamLength(String streamKey) {
        try {
            Long size = stringRedisTemplate.opsForStream().size(streamKey);
            return size == null ? 0L : size;
        } catch (Exception e) {
            log.debug("读取 Stream 长度失败 streamKey={}", streamKey, e);
            return 0L;
        }
    }

    /**
     * 安全读取指定 Stream 消费者组的未确认 Pending 总数，组不存在或异常时返回 0。
     *
     * @param streamKey Stream Key
     * @return Pending 未确认条数
     */
    private long readPendingCount(String streamKey) {
        try {
            PendingMessagesSummary summary = stringRedisTemplate.opsForStream()
                    .pending(streamKey, RedisQueueConsumer.CONSUMER_GROUP);
            return summary == null ? 0L : summary.getTotalPendingMessages();
        } catch (Exception e) {
            log.debug("读取 Stream Pending 汇总失败 streamKey={}", streamKey, e);
            return 0L;
        }
    }

    /**
     * 将 Redis List 中的原始死信 JSON 转换为展示视图；损坏 JSON 降级返回原始预览，不中断列表查询。
     *
     * @param raw 原始字符串
     * @return 死信视图对象
     */
    private DeadLetterMessageVO toDeadLetterVO(String raw) {
        try {
            QueueMessage msg = JSON.parseObject(raw, QueueMessage.class);
            if (msg == null) {
                return buildMalformedVO(raw);
            }
            String bodyText = msg.getBody() == null
                    ? ""
                    : new String(msg.getBody(), StandardCharsets.UTF_8);
            return DeadLetterMessageVO.builder()
                    .messageId(msg.getMessageId())
                    .topic(msg.getTopic())
                    .tag(msg.getTag())
                    .retryCount(msg.getRetryCount() == null ? 0 : msg.getRetryCount())
                    .replayCount(msg.getReplayCount() == null ? 0 : msg.getReplayCount())
                    .lastError(msg.getLastError())
                    .failedAt(msg.getFailedAt())
                    .bodyPreview(truncateText(bodyText))
                    .rawValid(true)
                    .build();
        } catch (Exception e) {
            return buildMalformedVO(raw);
        }
    }

    /**
     * 为无法反序列化的异常死信记录构造降级展示对象。
     *
     * @param raw 原始文本
     * @return 降级视图对象
     */
    private DeadLetterMessageVO buildMalformedVO(String raw) {
        return DeadLetterMessageVO.builder()
                .rawValid(false)
                .lastError("原始死信记录无法解析为 QueueMessage JSON")
                .bodyPreview(truncateText(raw == null ? "" : raw))
                .build();
    }

    /**
     * 截断超长文本，避免管理端分页接口返回过大响应体。
     *
     * @param text 原始文本
     * @return 截断后的文本
     */
    private String truncateText(String text) {
        if (text == null || text.length() <= MAX_BODY_PREVIEW_LENGTH) {
            return text == null ? "" : text;
        }
        return text.substring(0, MAX_BODY_PREVIEW_LENGTH) + "...";
    }
}
