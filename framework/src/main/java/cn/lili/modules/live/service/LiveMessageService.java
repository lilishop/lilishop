package cn.lili.modules.live.service;

import cn.lili.modules.live.entity.dos.LiveMessage;
import cn.lili.modules.live.entity.dto.LiveMessageSearchDTO;
import com.baomidou.mybatisplus.core.metadata.IPage;

/**
 * @author chc
 * @since 2022/6/2114:46
 */
public interface LiveMessageService {

    /**
     * 按主键查询直播消息
     *
     * @param id 主键ID
     * @return 直播消息
     */
    LiveMessage getById(String id);

    /**
     * 保存直播消息
     *
     * @param entity 直播消息实体
     * @return 是否保存成功
     */
    boolean save(LiveMessage entity);

    /**
     * 按主键更新直播消息
     *
     * @param entity 直播消息实体
     * @return 是否更新成功
     */
    boolean updateById(LiveMessage entity);

    /**
     * 查询直播消息分页
     * @param liveMessageSearchDTO 查询参数
     * @return 直播消息分页
     */
    IPage<LiveMessage> queryMessagePage(LiveMessageSearchDTO liveMessageSearchDTO);

     /**
      * 根据用户ID删除直播消息
      * @param userId 用户ID
      * @return 是否删除成功
      */
     boolean removeByUserId(String liveId, String userId);
}
