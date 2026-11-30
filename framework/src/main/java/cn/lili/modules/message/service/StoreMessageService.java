package cn.lili.modules.message.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.message.entity.dos.StoreMessage;
import cn.lili.modules.message.entity.vos.StoreMessageQueryVO;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.List;

/**
 * 店铺接收消息业务层
 *
 * @author Chopper
 * @since 2020/11/17 3:44 下午
 */
public interface StoreMessageService {

    /**
     * 根据 ID 查询店铺站内信
     *
     * @param id 站内信 ID
     * @return 店铺站内信，不存在时返回 null
     */
    StoreMessage getById(String id);

    /**
     * 按条件更新店铺站内信（如店铺更名同步更新）
     *
     * @param updateWrapper 更新条件
     * @return 是否更新成功
     */
    boolean update(Wrapper<StoreMessage> updateWrapper);

    /**
     * 通过消息id删除
     *
     * @param messageId 消息ID
     * @return 操作结果
     */
    boolean deleteByMessageId(String messageId);

    /**
     * 多条件分页获取
     *
     * @param storeMessageQueryVO 店铺消息查询VO
     * @param pageVO              分页
     * @return 店铺消息分页
     */
    IPage<StoreMessage> getPage(StoreMessageQueryVO storeMessageQueryVO, PageVO pageVO);

    /**
     * 保存店铺消息信息
     *
     * @param messages 消息
     * @return 操作状态
     */
    boolean save(List<StoreMessage> messages);

    /**
     * 修改店铺消息状态
     *
     * @param status 状态
     * @param id     id
     * @return 操作状态
     */
    boolean editStatus(String status, String id);
}
