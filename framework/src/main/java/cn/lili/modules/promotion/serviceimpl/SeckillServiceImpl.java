package cn.lili.modules.promotion.serviceimpl;

import cn.hutool.core.convert.Convert;
import cn.hutool.core.date.DatePattern;
import cn.hutool.core.date.DateTime;
import cn.hutool.core.date.DateUtil;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.promotion.entity.dos.Seckill;
import cn.lili.modules.promotion.entity.dos.SeckillApply;
import cn.lili.modules.promotion.entity.dto.search.BasePromotionsSearchParams;
import cn.lili.modules.promotion.entity.dto.search.SeckillSearchParams;
import cn.lili.modules.promotion.entity.vos.SeckillVO;
import cn.lili.modules.promotion.mapper.SeckillMapper;
import cn.lili.modules.promotion.service.SeckillApplyService;
import cn.lili.modules.promotion.service.SeckillService;
import cn.lili.modules.promotion.support.PromotionLifecycleSupport;
import cn.lili.modules.promotion.support.SeckillMetadataSupport;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.SeckillSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import cn.lili.common.utils.JsonUtil;
import lombok.RequiredArgsConstructor;
import org.springframework.beans.BeanUtils;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.Arrays;
import java.util.Date;
import java.util.List;

/**
 * 秒杀活动业务层实现
 * 活动与申请共用基础维护组件，申请服务不再反向依赖本服务。
 *
 * @author Chopper
 * @since 2020/8/21
 */
@Service
@RequiredArgsConstructor
public class SeckillServiceImpl implements SeckillService {

    /** 秒杀活动持久层 */
    private final SeckillMapper seckillMapper;

    /** 促销生命周期支撑组件 */
    private final PromotionLifecycleSupport promotionLifecycle;

    /** 系统设置服务 */
    private final SettingService settingService;

    /** 秒杀申请服务 */
    private final SeckillApplyService seckillApplyService;

    /** 秒杀活动元数据支撑组件 */
    private final SeckillMetadataSupport seckillMetadata;

    @Override
    public Seckill getById(String id) {
        return promotionLifecycle.getById(seckillMapper, id);
    }

    @Override
    public List<Seckill> list(Wrapper<Seckill> queryWrapper) {
        return promotionLifecycle.list(seckillMapper, queryWrapper);
    }

    @Override
    public long count(Wrapper<Seckill> queryWrapper) {
        return promotionLifecycle.count(seckillMapper, queryWrapper);
    }

    @Override
    public boolean updateById(Seckill entity) {
        return promotionLifecycle.updateById(seckillMapper, entity);
    }

    @Override
    public <S extends BasePromotionsSearchParams> IPage<Seckill> pageFindAll(S searchParams, PageVO page) {
        return promotionLifecycle.pageFindAll(seckillMapper, searchParams, page);
    }

    @Override
    public <S extends BasePromotionsSearchParams> List<Seckill> listFindAll(S searchParams) {
        return promotionLifecycle.listFindAll(seckillMapper, searchParams);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean savePromotions(Seckill promotions) {
        return promotionLifecycle.savePromotions(seckillMapper, this, promotions);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updateStatus(List<String> ids, Long startTime, Long endTime) {
        return promotionLifecycle.updateStatus(seckillMapper, this, ids, startTime, endTime);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean removePromotions(List<String> ids) {
        return promotionLifecycle.removePromotions(seckillMapper, this, ids);
    }

    @Override
    public void checkPromotions(Seckill promotions) {
        promotionLifecycle.checkPromotions(this, promotions);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updatePromotionsGoods(Seckill promotions) {
        return promotionLifecycle.updatePromotionsGoods(this, promotions);
    }

    @Override
    public SeckillVO getSeckillDetail(String id) {
        Seckill seckill = this.checkSeckillExist(id);
        SeckillVO seckillVO = new SeckillVO();
        BeanUtils.copyProperties(seckill, seckillVO);
        SeckillSearchParams searchParams = new SeckillSearchParams();
        searchParams.setSeckillId(id);
        seckillVO.setSeckillApplyList(this.seckillApplyService.getSeckillApplyList(searchParams));
        return seckillVO;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void init() {
        // 清除演示数据
        List<Seckill> seckillList = this.list(new QueryWrapper<>());
        for (Seckill seckill : seckillList) {
            seckill.setStartTime(null);
            seckill.setEndTime(null);
            this.updateGoodsIndex(seckill);
        }
        seckillMapper.delete(new QueryWrapper<>());

        Setting setting = settingService.get(SettingEnum.SECKILL_SETTING.name());
        SeckillSetting seckillSetting = JsonUtil.fromJson(setting.getSettingValue(), SeckillSetting.class);

        for (int i = 1; i <= PRE_CREATION; i++) {
            Seckill seckill = new Seckill(i, seckillSetting.getHours(), seckillSetting.getSeckillRule());
            this.savePromotions(seckill);
        }
    }

    @Override
    public long getApplyNum() {
        DateTime now = DateUtil.date();
        LambdaQueryWrapper<Seckill> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.ge(Seckill::getApplyEndTime, now);
        queryWrapper.le(Seckill::getStartTime, now);
        queryWrapper.ge(Seckill::getEndTime, now);
        Long total = seckillMapper.selectCount(queryWrapper);
        return total == null ? 0L : total;
    }

    @Override
    public void updateSeckillGoodsNum(String seckillId) {
        seckillMetadata.updateSeckillGoodsNum(seckillId);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updatePromotions(Seckill promotions) {
        this.checkStatus(promotions);
        this.checkPromotions(promotions);
        // 如果申请结束时间在当前时间之前
        if (promotions.getApplyEndTime().before(new Date()) || promotions.getApplyEndTime().after(promotions.getStartTime())) {
            throw new ServiceException(ResultCode.APPLY_END_TIME_ERROR);
        }
        boolean result = this.updateById(promotions);
        seckillApplyService.updateSeckillApplyTime(promotions);
        return result;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void syncSeckillScope(Seckill seckill, List<SeckillApply> seckillApplies) {
        seckillMetadata.syncSeckillScope(seckill, seckillApplies);
        if (seckillApplies != null && !seckillApplies.isEmpty()) {
            this.updateGoodsIndex(seckill);
        }
    }

    @Override
    public void removeSeckillSku(Seckill seckill, List<String> skuIds) {
        // Elasticsearch 已移除
    }

    @Override
    public void setSeckillApplyTime(Seckill seckill, SeckillApply seckillApply) {
        seckillMetadata.setSeckillApplyTime(seckill, seckillApply);
    }

    @Override
    public void initPromotion(Seckill promotions) {
        SeckillService.super.initPromotion(promotions);
        if (promotions.getStartTime() != null && promotions.getEndTime() == null) {
            promotions.setEndTime(DateUtil.endOfDay(promotions.getStartTime()));
        }
        if (promotions.getApplyEndTime() == null && promotions.getStartTime() != null) {
            promotions.setApplyEndTime(promotions.getStartTime());
        }
    }

    @Override
    public void checkStatus(Seckill promotions) {
        promotionLifecycle.checkStatus(this, promotions);
        if (promotions.getStartTime() != null && CharSequenceUtil.isNotEmpty(promotions.getHours())) {
            Integer[] split = Convert.toIntArray(promotions.getHours().split(","));
            Arrays.sort(split);
            String startTimeStr = DateUtil.format(promotions.getStartTime(), DatePattern.NORM_DATE_PATTERN) + " " + split[0] + ":00";
            promotions.setStartTime(DateUtil.parse(startTimeStr, DatePattern.NORM_DATETIME_MINUTE_PATTERN));
            promotions.setEndTime(DateUtil.endOfDay(promotions.getStartTime()));
        }
    }

    @Override
    public PromotionTypeEnum getPromotionType() {
        return PromotionTypeEnum.SECKILL;
    }

    /**
     * 检查该秒杀活动是否存在
     *
     * @param id 秒杀活动编号
     * @return 秒杀活动信息
     */
    private Seckill checkSeckillExist(String id) {
        Seckill seckill = this.getById(id);
        if (seckill == null) {
            throw new ServiceException(ResultCode.SECKILL_NOT_EXIST_ERROR);
        }
        return seckill;
    }
}
