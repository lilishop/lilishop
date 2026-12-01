package cn.lili.modules.store.serviceimpl;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.store.entity.dos.StoreAddress;
import cn.lili.modules.store.mapper.StoreAddressMapper;
import cn.lili.modules.store.service.StoreAddressService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

/**
 * 店铺地址（自提点）业务层实现
 *
 * @author Bulbasaur
 * @since 2020/11/22 16:00
 */
@Service
@RequiredArgsConstructor
public class StoreAddressServiceImpl implements StoreAddressService {

    /** 店铺自提点数据访问层 */
    private final StoreAddressMapper storeAddressMapper;

    @Override
    public StoreAddress getById(String id) {
        return storeAddressMapper.selectById(id);
    }

    @Override
    public boolean save(StoreAddress storeAddress) {
        return storeAddressMapper.insert(storeAddress) > 0;
    }

    @Override
    public boolean updateById(StoreAddress storeAddress) {
        return storeAddressMapper.updateById(storeAddress) > 0;
    }

    @Override
    public IPage<StoreAddress> getStoreAddress(String storeId, PageVO pageVo) {
        return storeAddressMapper.selectPage(PageUtil.initPage(pageVo),
                Wrappers.<StoreAddress>lambdaQuery().eq(StoreAddress::getStoreId, storeId));
    }

    @Override
    public StoreAddress addStoreAddress(String storeId, StoreAddress storeAddress) {
        //获取当前登录商家账号
        storeAddress.setStoreId(storeId);
        //添加自提点
        storeAddressMapper.insert(storeAddress);
        return storeAddress;
    }

    @Override
    public StoreAddress editStoreAddress(String storeId, StoreAddress storeAddress) {
        //获取当前登录商家账号
        storeAddress.setStoreId(storeId);
        //更新自提点
        storeAddressMapper.updateById(storeAddress);
        return storeAddress;
    }

    @Override
    public Boolean removeStoreAddress(String id) {
        return storeAddressMapper.deleteById(id) > 0;
    }
}