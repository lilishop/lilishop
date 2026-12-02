package cn.lili.modules.member.serviceimpl;

import cn.lili.common.security.context.UserContext;
import cn.lili.modules.member.mapper.StoreLogisticsMapper;
import cn.lili.modules.member.service.StoreLogisticsService;
import cn.lili.modules.store.entity.dos.StoreLogistics;
import cn.lili.modules.store.entity.dto.StoreLogisticsCustomerDTO;
import cn.lili.modules.system.entity.vo.StoreLogisticsVO;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 物流公司业务层实现
 *
 * @author Chopper
 * @since 2020/11/17 8:02 下午
 */
@Service
@RequiredArgsConstructor
public class StoreLogisticsServiceImpl implements StoreLogisticsService {

    /** 店铺物流公司数据访问层 */
    private final StoreLogisticsMapper storeLogisticsMapper;

    @Override
    public StoreLogistics getOne(Wrapper<StoreLogistics> queryWrapper) {
        return storeLogisticsMapper.selectOne(queryWrapper);
    }

    @Override
    public boolean update(Wrapper<StoreLogistics> updateWrapper) {
        return storeLogisticsMapper.update(null, updateWrapper) > 0;
    }

    @Override
    public List<StoreLogisticsVO> getStoreLogistics(String storeId) {
        return storeLogisticsMapper.getStoreLogistics(storeId);
    }

    @Override
    public List<StoreLogisticsVO> getStoreSelectedLogistics(String storeId) {
        return storeLogisticsMapper.getSelectedStoreLogistics(storeId);
    }

    @Override
    public List<String> getStoreSelectedLogisticsName(String storeId) {
        return storeLogisticsMapper.getSelectedStoreLogisticsName(storeId);
    }

    @Override
    public List<StoreLogisticsVO> getStoreSelectedLogisticsUseFaceSheet(String storeId) {
        return storeLogisticsMapper.getSelectedStoreLogisticsUseFaceSheet(storeId);
    }

    @Override
    public StoreLogistics update(String logisticsId, String storeId, StoreLogisticsCustomerDTO storeLogisticsCustomerDTO) {
        LambdaQueryWrapper<StoreLogistics> lambdaQueryWrapper = Wrappers.lambdaQuery();
        lambdaQueryWrapper.eq(StoreLogistics::getLogisticsId, logisticsId);
        lambdaQueryWrapper.eq(StoreLogistics::getStoreId, storeId);
        storeLogisticsMapper.delete(lambdaQueryWrapper);
        StoreLogistics resultStoreLogistics = new StoreLogistics(storeLogisticsCustomerDTO);
        resultStoreLogistics.setStoreId(storeId);
        resultStoreLogistics.setLogisticsId(logisticsId);
        storeLogisticsMapper.insert(resultStoreLogistics);
        return resultStoreLogistics;
    }

    @Override
    public StoreLogistics getStoreLogisticsInfo(String logisticsId) {
        String storeId = UserContext.requireCurrentStoreId();
        return storeLogisticsMapper.selectOne(new LambdaQueryWrapper<StoreLogistics>()
                .eq(StoreLogistics::getStoreId, storeId)
                .eq(StoreLogistics::getLogisticsId, logisticsId));
    }

    @Override
    public List<StoreLogisticsVO> getOpenStoreLogistics(String storeId) {
        List<StoreLogisticsVO> openStoreLogistics = storeLogisticsMapper.getOpenStoreLogistics(storeId);
        for (StoreLogisticsVO storeLogisticsVO : openStoreLogistics) {
            storeLogisticsVO.setSelected("1");
        }
        return openStoreLogistics;
    }

    @Override
    public List<StoreLogisticsVO> getCloseStoreLogistics(String storeId) {
        return storeLogisticsMapper.getCloseStroreLogistics(storeId);
    }

    @Override
    public StoreLogistics add(String logisticsId, String storeId, StoreLogisticsCustomerDTO storeLogisticsCustomerDTO) {
        // 判断是否已经选择过，如果没有选择则进行添加
        LambdaQueryWrapper<StoreLogistics> lambdaQueryWrapper = Wrappers.lambdaQuery();
        lambdaQueryWrapper.eq(StoreLogistics::getLogisticsId, logisticsId);
        lambdaQueryWrapper.eq(StoreLogistics::getStoreId, storeId);
        StoreLogistics storeLogistics = null;
        if (storeLogisticsMapper.selectOne(lambdaQueryWrapper) == null) {
            storeLogistics = new StoreLogistics(storeLogisticsCustomerDTO);
            storeLogistics.setStoreId(storeId);
            storeLogistics.setLogisticsId(logisticsId);
            storeLogisticsMapper.insert(storeLogistics);
            return storeLogistics;
        }
        return null;
    }

    @Override
    public boolean removeStoreLogistics(String logisticsId, String storeId) {
        return storeLogisticsMapper.delete(new LambdaQueryWrapper<StoreLogistics>()
                .eq(StoreLogistics::getLogisticsId, logisticsId)
                .eq(StoreLogistics::getStoreId, storeId)) > 0;
    }

}
