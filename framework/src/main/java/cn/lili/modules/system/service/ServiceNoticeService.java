package cn.lili.modules.system.service;

import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.SearchVO;
import cn.lili.modules.system.entity.dos.ServiceNotice;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.List;

/**
 * 服务订阅消息业务层
 *
 * @author Chopper
 * @since 2020/11/17 8:02 下午
 */
public interface ServiceNoticeService {

    /**
     * 根据 ID 查询服务订阅消息
     *
     * @param id 消息 ID
     * @return 服务订阅消息，不存在时返回 null
     */
    ServiceNotice getById(String id);

    /**
     * 新增或更新服务订阅消息
     *
     * @param serviceNotice 服务订阅消息实体
     * @return 是否保存成功
     */
    boolean saveOrUpdate(ServiceNotice serviceNotice);

    /**
     * 根据 ID 列表批量删除服务订阅消息
     *
     * @param ids 消息 ID 列表
     * @return 是否删除成功
     */
    boolean removeByIds(List<String> ids);

    /**
     * 服务订阅消息分页查询
     *
     * @param entity   查询参数
     * @param searchVO 查询条件
     * @param pageVO   分页参数
     * @return 分页结果
     */
    IPage<ServiceNotice> getByPage(ServiceNotice entity, SearchVO searchVO, PageVO pageVO);
}
