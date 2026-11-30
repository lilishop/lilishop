package cn.lili.modules.system.serviceimpl;

import cn.lili.modules.system.entity.dos.TimedTask;
import cn.lili.modules.system.mapper.TimedTaskMapper;
import cn.lili.modules.system.service.TimedTaskService;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 定时任务业务层实现
 *
 * @author Bulbasaur
 * @since 2026-10-29
 */
@Service
@RequiredArgsConstructor
public class TimedTaskServiceImpl implements TimedTaskService {

    /** 定时任务存储层 */
    private final TimedTaskMapper timedTaskMapper;

    @Override
    public List<TimedTask> list() {
        return timedTaskMapper.selectList(null);
    }

    @Override
    public TimedTask getById(String id) {
        return timedTaskMapper.selectById(id);
    }

    @Override
    public boolean updateById(TimedTask timedTask) {
        return timedTaskMapper.updateById(timedTask) > 0;
    }
}
