package cn.lili.modules.system.service;

import cn.lili.modules.system.entity.dos.TimedTask;

import java.util.List;

/**
 * 定时任务业务层
 *
 * @author Bulbasaur
 * @since 2026-10-29
 */
public interface TimedTaskService {

    /**
     * 查询全部定时任务配置
     *
     * @return 定时任务列表
     */
    List<TimedTask> list();

    /**
     * 根据 ID 查询定时任务
     *
     * @param id 任务 ID
     * @return 定时任务，不存在时返回 null
     */
    TimedTask getById(String id);

    /**
     * 根据 ID 更新定时任务
     *
     * @param timedTask 定时任务实体
     * @return 是否更新成功
     */
    boolean updateById(TimedTask timedTask);
}
