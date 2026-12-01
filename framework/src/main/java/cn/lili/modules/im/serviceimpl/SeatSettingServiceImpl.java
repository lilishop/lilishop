package cn.lili.modules.im.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.im.entity.dos.SeatSetting;
import cn.lili.modules.im.mapper.SeatSettingMapper;
import cn.lili.modules.im.service.SeatSettingService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

/**
 * 坐席设置业务层实现
 *
 * @author pikachu
 * @since 2020-02-18 16:18:56
 */
@Service
@Transactional(rollbackFor = Exception.class)
@RequiredArgsConstructor
public class SeatSettingServiceImpl implements SeatSettingService {

    /** 坐席设置数据访问 */
    private final SeatSettingMapper seatSettingMapper;

    @Override
    public SeatSetting getSetting(String storeId) {
        LambdaQueryWrapper<SeatSetting> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.eq(SeatSetting::getTenantId, storeId);
        SeatSetting seatSetting = seatSettingMapper.selectOne(queryWrapper);
        if (seatSetting == null) {
            seatSetting = new SeatSetting();
            seatSetting.setOutLineAutoReply("您好，我现在不在线，请您留下关键内容和联系方式，我看到后会立马回电。");
            seatSetting.setLongTermAutoReply("您好，我正在查阅相关资料，请您稍等。");
            seatSetting.setWelcome("您好，请问有什么可以帮您？");
            seatSetting.setTenantId(storeId);
            seatSettingMapper.insert(seatSetting);
        }
        return seatSetting;
    }

    @Override
    public SeatSetting updateByStore(SeatSetting seatSetting) {
        SeatSetting oldSetting = seatSettingMapper.selectById(seatSetting.getId());
        if (oldSetting.getTenantId().equals(seatSetting.getTenantId())) {
            seatSettingMapper.updateById(seatSetting);
        } else {
            throw new ServiceException(ResultCode.ERROR);
        }
        return seatSetting;
    }
}