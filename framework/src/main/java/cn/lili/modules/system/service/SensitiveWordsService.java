package cn.lili.modules.system.service;

import cn.lili.modules.system.entity.dos.SensitiveWords;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.List;

/**
 * 敏感词业务层
 *
 * @author Bulbasaur
 * @since 2020/11/17 8:02 下午
 */
public interface SensitiveWordsService {

    /**
     * 查询全部敏感词列表
     *
     * @return 敏感词列表
     */
    List<SensitiveWords> list();

    /**
     * 根据 ID 查询敏感词
     *
     * @param id 敏感词 ID
     * @return 敏感词实体，不存在时返回 null
     */
    SensitiveWords getById(String id);

    /**
     * 分页查询敏感词
     *
     * @param page 分页对象
     * @return 敏感词分页结果
     */
    IPage<SensitiveWords> page(IPage<SensitiveWords> page);

    /**
     * 新增敏感词
     *
     * @param sensitiveWords 敏感词实体
     * @return 是否保存成功
     */
    boolean save(SensitiveWords sensitiveWords);

    /**
     * 根据 ID 更新敏感词
     *
     * @param sensitiveWords 敏感词实体
     * @return 是否更新成功
     */
    boolean updateById(SensitiveWords sensitiveWords);

    /**
     * 根据 ID 列表批量删除敏感词
     *
     * @param ids 敏感词 ID 列表
     * @return 是否删除成功
     */
    boolean removeByIds(List<String> ids);

    /**
     * 重新写入缓存
     */
    void resetCache();
}
