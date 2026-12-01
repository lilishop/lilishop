package cn.lili.modules.wechat.service;

import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.SearchVO;
import cn.lili.modules.wechat.entity.dos.WechatMPMessage;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.Collection;
import java.util.List;

/**
 * 微信小程序消息订阅 业务层
 *
 * @author Chopper
 */
public interface WechatMPMessageService {

    /**
     * 按主键查询小程序订阅消息模版
     *
     * @param id 主键ID
     * @return 订阅消息模版
     */
    WechatMPMessage getById(String id);

    /**
     * 按条件查询单条小程序订阅消息模版
     *
     * @param queryWrapper 查询条件
     * @param throwEx      命中多条时是否抛异常
     * @return 订阅消息模版
     */
    WechatMPMessage getOne(Wrapper<WechatMPMessage> queryWrapper, boolean throwEx);

    /**
     * 保存小程序订阅消息模版
     *
     * @param entity 订阅消息模版实体
     * @return 是否保存成功
     */
    boolean save(WechatMPMessage entity);

    /**
     * 按主键更新小程序订阅消息模版
     *
     * @param entity 订阅消息模版实体
     * @return 是否更新成功
     */
    boolean updateById(WechatMPMessage entity);

    /**
     * 按主键集合批量删除小程序订阅消息模版
     *
     * @param ids 主键ID集合
     * @return 是否删除成功
     */
    boolean removeByIds(Collection<String> ids);

    /**
     * 初始化微信消息订阅模版
     */
    void init();

    /**
     * 微信小程序消息订阅分页查询
     *
     * @param entity 查询实体
     * @param searchVO 查询条件
     * @param pageVO 分页参数
     * @return 分页结果
     */
    IPage<WechatMPMessage> getByPage(WechatMPMessage entity, SearchVO searchVO, PageVO pageVO);

    /**
     * 查询所有已启用的小程序消息订阅模版
     *
     * @return 已启用的小程序消息订阅模版列表
     */
    List<WechatMPMessage> listEnabled();
}
