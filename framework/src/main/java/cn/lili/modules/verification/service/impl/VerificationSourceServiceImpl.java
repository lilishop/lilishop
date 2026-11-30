package cn.lili.modules.verification.service.impl;

import cn.lili.cache.Cache;
import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.SearchVO;
import cn.lili.modules.system.mapper.VerificationSourceMapper;
import cn.lili.modules.verification.entity.dos.VerificationSource;
import cn.lili.modules.verification.entity.dto.VerificationDTO;
import cn.lili.modules.verification.entity.enums.VerificationSourceEnum;
import cn.lili.modules.verification.service.VerificationSourceService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.ArrayList;
import java.util.List;

/**
 * 验证码资源维护 业务层实现
 *
 * @author Chopper
 * @since 2020/11/17 3:48 下午
 */
@Service
@RequiredArgsConstructor
public class VerificationSourceServiceImpl implements VerificationSourceService {

    /** 验证码资源存储层 */
    private final VerificationSourceMapper verificationSourceMapper;
    /** 验证码资源缓存 */
    private final Cache<VerificationDTO> cache;

    @Override
    public VerificationSource getById(String id) {
        return verificationSourceMapper.selectById(id);
    }

    @Override
    public boolean save(VerificationSource verificationSource) {
        return verificationSourceMapper.insert(verificationSource) > 0;
    }

    @Override
    public boolean updateById(VerificationSource verificationSource) {
        return verificationSourceMapper.updateById(verificationSource) > 0;
    }

    @Override
    public boolean removeByIds(List<String> ids) {
        if (ids == null || ids.isEmpty()) {
            return false;
        }
        return verificationSourceMapper.deleteBatchIds(ids) > 0;
    }

    @Override
    public VerificationDTO initCache() {
        List<VerificationSource> dbList = verificationSourceMapper.selectList(null);
        List<VerificationSource> resourceList = new ArrayList<>();
        List<VerificationSource> sliderList = new ArrayList<>();
        for (VerificationSource item : dbList) {
            if (item.getType().equals(VerificationSourceEnum.RESOURCE.name())) {
                resourceList.add(item);
            } else if (item.getType().equals(VerificationSourceEnum.SLIDER.name())) {
                sliderList.add(item);
            }
        }
        VerificationDTO verificationDTO = new VerificationDTO();
        verificationDTO.setVerificationResources(resourceList);
        verificationDTO.setVerificationSlider(sliderList);
        cache.put(VERIFICATION_CACHE, verificationDTO);
        return verificationDTO;
    }

    @Override
    public VerificationDTO getVerificationCache() {
        VerificationDTO verificationDTO;
        try {
            verificationDTO = cache.get(VERIFICATION_CACHE);
        } catch (ClassCastException cce) {
            verificationDTO = null;
        }
        if (verificationDTO == null || verificationDTO.getVerificationResources().isEmpty() || verificationDTO.getVerificationSlider().isEmpty()) {
            return initCache();
        }
        return verificationDTO;
    }

    @Override
    public IPage<VerificationSource> getByPage(VerificationSource entity, SearchVO searchVO, PageVO pageVO) {
        return verificationSourceMapper.selectPage(PageUtil.initPage(pageVO), PageUtil.initWrapper(entity, searchVO));
    }
}
