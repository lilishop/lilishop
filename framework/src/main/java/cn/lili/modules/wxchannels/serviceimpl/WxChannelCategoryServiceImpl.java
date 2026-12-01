package cn.lili.modules.wxchannels.serviceimpl;

import cn.hutool.core.collection.CollUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.vo.PageVO;
import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.modules.wxchannels.entity.dos.WxChannelCategory;
import cn.lili.modules.wxchannels.entity.dto.WxChannelCategorySubmitDTO;
import cn.lili.modules.wxchannels.entity.dto.WxChannelCategorySubmitItemDTO;
import cn.lili.modules.wxchannels.entity.dto.WxChannelsCategoryDTO;
import cn.lili.modules.wxchannels.entity.enums.WxChannelCategoryStatus;
import cn.lili.modules.wxchannels.mapper.WxChannelCategoryMapper;
import cn.lili.modules.wxchannels.service.WxChannelCategoryService;
import cn.lili.modules.wxchannels.service.WxChannelsApiService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.util.StringUtils;

import java.util.Date;
import java.util.List;
import java.util.concurrent.TimeUnit;
import java.util.stream.Collectors;

/**
 * 视频号小店-类目申请业务实现
 */
@Service
@RequiredArgsConstructor
public class WxChannelCategoryServiceImpl implements WxChannelCategoryService {

    /** 视频号类目申请数据访问 */
    private final WxChannelCategoryMapper wxChannelCategoryMapper;
    /** 缓存服务 */
    private final Cache cache;
    /** 视频号开放接口服务 */
    private final WxChannelsApiService wxChannelsApiService;

    @Override
    public boolean updateById(WxChannelCategory entity) {
        return wxChannelCategoryMapper.updateById(entity) > 0;
    }

    @Override
    public boolean removeById(String id) {
        return wxChannelCategoryMapper.deleteById(id) > 0;
    }

    @Override
    public IPage<WxChannelCategory> page(PageVO page, String status) {
        LambdaQueryWrapper<WxChannelCategory> wrapper = new LambdaQueryWrapper<>();
        if (StringUtils.hasText(status)) {
            wrapper.eq(WxChannelCategory::getStatus, status);
        }
        wrapper.orderByDesc(WxChannelCategory::getCreateTime);
        return wxChannelCategoryMapper.selectPage(PageUtil.initPage(page), wrapper);
    }

    @Override
    public void submit(WxChannelCategorySubmitDTO dto) {
        if (dto == null || CollUtil.isEmpty(dto.getItems())) {
            throw new ServiceException(ResultCode.PARAMS_ERROR);
        }
        if (dto.getItems().size() > 10) {
            throw new ServiceException(ResultCode.ERROR);
        }
        List<WxChannelCategory> list = dto.getItems().stream().map(this::toEntity).collect(Collectors.toList());
        wxChannelCategoryMapper.insert(list);
    }

    @Override
    public List<WxChannelsCategoryDTO> listAllThirdCategory(boolean forceRefresh) {
        String key = CachePrefix.WX_CHANNELS_THIRD_CATEGORY.getPrefix() + "all";
        if (!forceRefresh) {
            List<WxChannelsCategoryDTO> cached = (List<WxChannelsCategoryDTO>) cache.get(key);
            if (cached != null) {
                return cached;
            }
        }
        List<WxChannelsCategoryDTO> list = wxChannelsApiService.getThirdCategories();
        if (list != null && !list.isEmpty()) {
            cache.put(key, list, 1L, TimeUnit.DAYS);
        }
        return list;
    }

    /**
     * 将单条类目提审入参转换为待审核状态的类目申请实体。
     *
     * @param item 单条类目提审参数
     * @return 待审核状态的类目申请实体
     */
    private WxChannelCategory toEntity(WxChannelCategorySubmitItemDTO item) {
        WxChannelCategory e = new WxChannelCategory();
        e.setWxCategoryId(item.getWxCategoryId());
        e.setWxCategoryName(item.getWxCategoryName());
        e.setPlatformCategoryId(item.getPlatformCategoryId());
        e.setPlatformCategoryName(item.getPlatformCategoryName());
        e.setMaterials(item.getMaterials());
        e.setStatus(WxChannelCategoryStatus.PENDING.name());
        e.setCreateTime(new Date());
        e.setUpdateTime(new Date());
        e.setDeleteFlag(false);
        return e;
    }
}
