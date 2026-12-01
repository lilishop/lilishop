package cn.lili.modules.page.service;

import cn.lili.modules.page.entity.dos.Feedback;
import com.baomidou.mybatisplus.core.metadata.IPage;

/**
 * 意见反馈业务层
 *
 * @author Chopper
 * @since 2020/11/18 11:40 上午
 */
public interface FeedbackService {

    /**
     * 保存意见反馈
     *
     * @param feedback 意见反馈实体
     * @return 是否保存成功
     */
    boolean save(Feedback feedback);

    /**
     * 根据 ID 查询意见反馈
     *
     * @param id 意见反馈 ID
     * @return 意见反馈，不存在时返回 null
     */
    Feedback getById(String id);

    /**
     * 分页查询意见反馈
     *
     * @param page 分页对象
     * @return 意见反馈分页结果
     */
    IPage<Feedback> page(IPage<Feedback> page);
}
