package cn.lili.cache.impl;

import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.data.redis.connection.RedisConnection;
import org.springframework.data.redis.connection.RedisKeyCommands;
import org.springframework.data.redis.core.Cursor;
import org.springframework.data.redis.core.RedisCallback;
import org.springframework.data.redis.core.RedisTemplate;
import org.springframework.data.redis.core.ScanOptions;
import org.springframework.data.redis.core.script.RedisScript;
import org.springframework.data.redis.serializer.RedisSerializer;
import org.springframework.data.redis.serializer.StringRedisSerializer;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.List;
import java.util.function.Consumer;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * RedisCache 生产保护行为（小批量 SCAN、分批 UNLINK 模糊删、Lua 原子自增过期）单元测试。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class RedisCacheTest {

    @Test
    @SuppressWarnings("unchecked")
    void keys_usesBoundedScanBatchSizeInsteadOfLongMaxValue() {
        RedisTemplate<Object, Object> redisTemplate = mock(RedisTemplate.class);
        RedisConnection connection = mock(RedisConnection.class);
        RedisKeyCommands keyCommands = mock(RedisKeyCommands.class);
        Cursor<byte[]> cursor = mock(Cursor.class);

        when(connection.keyCommands()).thenReturn(keyCommands);
        ArgumentCaptor<ScanOptions> optionsCaptor = ArgumentCaptor.forClass(ScanOptions.class);
        when(keyCommands.scan(optionsCaptor.capture())).thenReturn(cursor);
        doAnswer(invocation -> {
            Consumer<byte[]> consumer = invocation.getArgument(0);
            consumer.accept("prefix:1".getBytes(StandardCharsets.UTF_8));
            consumer.accept("prefix:2".getBytes(StandardCharsets.UTF_8));
            return null;
        }).when(cursor).forEachRemaining(any());
        when(redisTemplate.execute(any(RedisCallback.class))).thenAnswer(invocation -> {
            RedisCallback<?> callback = invocation.getArgument(0);
            return callback.doInRedis(connection);
        });

        RedisCache cache = new RedisCache(redisTemplate);
        List<Object> keys = cache.keys("prefix:*");

        assertEquals(List.of("prefix:1", "prefix:2"), keys);
        assertEquals(RedisCache.SCAN_BATCH_SIZE, optionsCaptor.getValue().getCount());
        assertEquals("prefix:*", optionsCaptor.getValue().getPattern());
        verify(redisTemplate, never()).keys(any());
    }

    @Test
    @SuppressWarnings("unchecked")
    void vagueDel_rejectsEmptyOrWildcardOnlyPrefixes() {
        RedisTemplate<Object, Object> redisTemplate = mock(RedisTemplate.class);
        RedisCache cache = new RedisCache(redisTemplate);

        assertThrows(IllegalArgumentException.class, () -> cache.vagueDel(null));
        assertThrows(IllegalArgumentException.class, () -> cache.vagueDel(""));
        assertThrows(IllegalArgumentException.class, () -> cache.vagueDel("   "));
        assertThrows(IllegalArgumentException.class, () -> cache.vagueDel("*"));
        assertThrows(IllegalArgumentException.class, () -> cache.vagueDel("**?"));
        verify(redisTemplate, never()).execute(any(RedisCallback.class));
        verify(redisTemplate, never()).unlink(any(Collection.class));
    }

    @Test
    @SuppressWarnings("unchecked")
    void vagueDel_unlinksMatchedKeysInFixedSizeBatches() {
        RedisTemplate<Object, Object> redisTemplate = mock(RedisTemplate.class);
        RedisConnection connection = mock(RedisConnection.class);
        RedisKeyCommands keyCommands = mock(RedisKeyCommands.class);
        Cursor<byte[]> cursor = mock(Cursor.class);

        when(connection.keyCommands()).thenReturn(keyCommands);
        when(keyCommands.scan(any(ScanOptions.class))).thenReturn(cursor);
        doAnswer(invocation -> {
            Consumer<byte[]> consumer = invocation.getArgument(0);
            for (int i = 0; i < 1200; i++) {
                consumer.accept(("perm:key:" + i).getBytes(StandardCharsets.UTF_8));
            }
            return null;
        }).when(cursor).forEachRemaining(any());
        when(redisTemplate.execute(any(RedisCallback.class))).thenAnswer(invocation -> {
            RedisCallback<?> callback = invocation.getArgument(0);
            return callback.doInRedis(connection);
        });

        List<Integer> batchSizes = new ArrayList<>();
        when(redisTemplate.unlink(any(Collection.class))).thenAnswer(invocation -> {
            Collection<?> batch = invocation.getArgument(0);
            batchSizes.add(batch.size());
            return (long) batch.size();
        });

        RedisCache cache = new RedisCache(redisTemplate);
        cache.vagueDel("perm:key:");

        verify(redisTemplate, times(3)).unlink(any(Collection.class));
        assertEquals(List.of(500, 500, 200), batchSizes);
    }

    @Test
    @SuppressWarnings("unchecked")
    void incrWithLiveTime_executesAtomicLuaScriptAndPreservesZeroBasedReturnValue() {
        RedisTemplate<Object, Object> redisTemplate = mock(RedisTemplate.class);
        when(redisTemplate.execute(
                eq(RedisCache.INCR_AND_EXPIRE_SCRIPT),
                eq(StringRedisSerializer.UTF_8),
                any(RedisSerializer.class),
                eq(Collections.singletonList("dup:req:1")),
                eq("5")
        )).thenReturn(0L, 1L);

        RedisCache cache = new RedisCache(redisTemplate);
        assertEquals(0L, cache.incr("dup:req:1", 5L));
        assertEquals(1L, cache.incr("dup:req:1", 5L));

        String scriptText = RedisCache.INCR_AND_EXPIRE_SCRIPT.getScriptAsString();
        assertTrue(scriptText.contains("redis.call('INCR', KEYS[1])"));
        assertTrue(scriptText.contains("redis.call('EXPIRE', KEYS[1], ttl)"));
        assertTrue(scriptText.contains("redis.call('TTL', KEYS[1]) == -1"));
        assertTrue(scriptText.contains("return current - 1"));
    }

    @Test
    @SuppressWarnings("unchecked")
    void incrWithoutLiveTime_executesAtomicLuaScriptWithZeroTtl() {
        RedisTemplate<Object, Object> redisTemplate = mock(RedisTemplate.class);
        when(redisTemplate.execute(
                any(RedisScript.class),
                eq(StringRedisSerializer.UTF_8),
                any(RedisSerializer.class),
                eq(Collections.singletonList("{Snowflake}")),
                eq("0")
        )).thenReturn(3L);

        RedisCache cache = new RedisCache(redisTemplate);
        assertEquals(3L, cache.incr("{Snowflake}"));
    }
}
