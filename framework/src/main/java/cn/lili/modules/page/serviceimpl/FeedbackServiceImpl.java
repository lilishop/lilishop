package cn.lili.modules.page.serviceimpl;

import cn.lili.modules.page.entity.dos.Feedback;
import cn.lili.modules.page.mapper.FeedbackMapper;
import cn.lili.modules.page.service.FeedbackService;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

/**
 * 意见反馈业务层实现
 *
 * @author Chopper
 * @since 2020/11/18 11:40 上午
 */
@Service
@RequiredArgsConstructor
public class FeedbackServiceImpl implements FeedbackService {

    /** 意见反馈存储层 */
    private final FeedbackMapper feedbackMapper;

    @Override
    public boolean save(Feedback feedback) {
        return feedbackMapper.insert(feedback) > 0;
    }

    @Override
    public Feedback getById(String id) {
        return feedbackMapper.selectById(id);
    }

    @Override
    public IPage<Feedback> page(IPage<Feedback> page) {
        return feedbackMapper.selectPage(page, null);
    }
}
