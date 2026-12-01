package cn.lili.modules.store.serviceimpl;

import cn.lili.modules.store.entity.dos.FreightTemplateChild;
import cn.lili.modules.store.mapper.FreightTemplateChildMapper;
import cn.lili.modules.store.service.FreightTemplateChildService;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.List;

/**
 * 配送子模板业务层实现
 *
 * @author Bulbasaur
 * @since 2020-03-07 09:24:33
 */
@Service
@RequiredArgsConstructor
public class FreightTemplateServiceChildImpl implements FreightTemplateChildService {

    /** 配送子模板数据访问层 */
    private final FreightTemplateChildMapper freightTemplateChildMapper;

    @Override
    public List<FreightTemplateChild> getFreightTemplateChild(String freightTemplateId) {
        return freightTemplateChildMapper.selectList(Wrappers.<FreightTemplateChild>lambdaQuery()
                .eq(FreightTemplateChild::getFreightTemplateId, freightTemplateId));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean addFreightTemplateChild(List<FreightTemplateChild> freightTemplateChildren) {
        if (freightTemplateChildren == null || freightTemplateChildren.isEmpty()) {
            return true;
        }
        freightTemplateChildMapper.insert(freightTemplateChildren);
        return true;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean removeFreightTemplate(String freightTemplateId) {
        return freightTemplateChildMapper.delete(Wrappers.<FreightTemplateChild>lambdaQuery()
                .eq(FreightTemplateChild::getFreightTemplateId, freightTemplateId)) > 0;
    }
}
