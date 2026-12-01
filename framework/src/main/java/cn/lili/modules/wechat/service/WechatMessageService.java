package cn.lili.modules.wechat.service;

import cn.lili.modules.wechat.entity.dos.WechatMessage;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.Collection;

/**
 * 微信消息 业务层
 *
 * @author Chopper
 */
public interface WechatMessageService {

    /**
     * 按主键查询公众号模板消息
     *
     * @param id 主键ID
     * @return 模板消息
     */
    WechatMessage getById(String id);

    /**
     * 按条件查询单条公众号模板消息
     *
     * @param queryWrapper 查询条件
     * @param throwEx      命中多条时是否抛异常
     * @return 模板消息
     */
    WechatMessage getOne(Wrapper<WechatMessage> queryWrapper, boolean throwEx);

    /**
     * 分页查询公众号模板消息
     *
     * @param page 分页参数
     * @return 分页结果
     */
    IPage<WechatMessage> page(IPage<WechatMessage> page);

    /**
     * 保存公众号模板消息
     *
     * @param entity 模板消息实体
     * @return 是否保存成功
     */
    boolean save(WechatMessage entity);

    /**
     * 按主键更新公众号模板消息
     *
     * @param entity 模板消息实体
     * @return 是否更新成功
     */
    boolean updateById(WechatMessage entity);

    /**
     * 按主键集合批量删除公众号模板消息
     *
     * @param ids 主键ID集合
     * @return 是否删除成功
     */
    boolean removeByIds(Collection<String> ids);

    /**
     * 初始化微信消息模版
     */
    void init();
}