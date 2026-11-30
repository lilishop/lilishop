package cn.lili.modules.system.serviceimpl;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.modules.system.entity.dos.SensitiveWords;
import cn.lili.modules.system.mapper.SensitiveWordsMapper;
import cn.lili.modules.system.service.SensitiveWordsService;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;
import java.util.stream.Collectors;

/**
 * 敏感词业务层实现
 *
 * @author Bulbasaur
 * @since 2020/11/17 8:02 下午
 */
@Service
@RequiredArgsConstructor
public class SensitiveWordsServiceImpl implements SensitiveWordsService {

    /** 敏感词存储层 */
    private final SensitiveWordsMapper sensitiveWordsMapper;
    /** 敏感词缓存 */
    private final Cache<List<String>> cache;

    @Override
    public List<SensitiveWords> list() {
        return sensitiveWordsMapper.selectList(null);
    }

    @Override
    public SensitiveWords getById(String id) {
        return sensitiveWordsMapper.selectById(id);
    }

    @Override
    public IPage<SensitiveWords> page(IPage<SensitiveWords> page) {
        return sensitiveWordsMapper.selectPage(page, null);
    }

    @Override
    public boolean save(SensitiveWords sensitiveWords) {
        return sensitiveWordsMapper.insert(sensitiveWords) > 0;
    }

    @Override
    public boolean updateById(SensitiveWords sensitiveWords) {
        return sensitiveWordsMapper.updateById(sensitiveWords) > 0;
    }

    @Override
    public boolean removeByIds(List<String> ids) {
        if (ids == null || ids.isEmpty()) {
            return false;
        }
        return sensitiveWordsMapper.deleteBatchIds(ids) > 0;
    }

    @Override
    public void resetCache() {
        List<SensitiveWords> sensitiveWordsList = sensitiveWordsMapper.selectList(null);
        if (sensitiveWordsList == null || sensitiveWordsList.isEmpty()) {
            return;
        }
        List<String> sensitiveWords = sensitiveWordsList.stream()
                .map(SensitiveWords::getSensitiveWord)
                .collect(Collectors.toList());
        cache.put(CachePrefix.SENSITIVE.getPrefix(), sensitiveWords);
    }
}
