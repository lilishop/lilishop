package cn.lili.modules.system.serviceimpl;

import cn.lili.common.utils.StringUtils;
import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.SearchVO;
import cn.lili.modules.system.entity.dos.ServiceNotice;
import cn.lili.modules.system.mapper.ServiceNoticeMapper;
import cn.lili.modules.system.service.ServiceNoticeService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 服务订阅消息业务层实现
 *
 * @author Chopper
 * @since 2020/11/17 8:02 下午
 */
@Service
@RequiredArgsConstructor
public class ServiceNoticeServiceImpl implements ServiceNoticeService {

    /** 服务订阅消息存储层 */
    private final ServiceNoticeMapper serviceNoticeMapper;

    @Override
    public ServiceNotice getById(String id) {
        return serviceNoticeMapper.selectById(id);
    }

    @Override
    public boolean saveOrUpdate(ServiceNotice serviceNotice) {
        if (StringUtils.isEmpty(serviceNotice.getId()) || serviceNoticeMapper.selectById(serviceNotice.getId()) == null) {
            return serviceNoticeMapper.insert(serviceNotice) > 0;
        }
        return serviceNoticeMapper.updateById(serviceNotice) > 0;
    }

    @Override
    public boolean removeByIds(List<String> ids) {
        if (ids == null || ids.isEmpty()) {
            return false;
        }
        return serviceNoticeMapper.deleteBatchIds(ids) > 0;
    }

    @Override
    public IPage<ServiceNotice> getByPage(ServiceNotice entity, SearchVO searchVO, PageVO pageVO) {
        return serviceNoticeMapper.selectPage(PageUtil.initPage(pageVO), PageUtil.initWrapper(entity, searchVO));
    }
}
