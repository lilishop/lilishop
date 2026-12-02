package cn.lili.modules.distribution.serviceimpl;

import cn.lili.modules.distribution.entity.vos.DistributionRecruitConditionProgressVO;
import cn.lili.modules.distribution.mapper.DistributionRecruitApplicationMapper;
import cn.lili.modules.distribution.service.DistributionCustomerRelationService;
import cn.lili.modules.distribution.support.DistributionMemberSupport;
import cn.lili.modules.distribution.support.DistributionParentBindSupport;
import cn.lili.modules.distribution.support.DistributionRecruitPendingTokenSupport;
import cn.lili.modules.distribution.support.DistributionRecruitSettingSupport;
import cn.lili.modules.distribution.support.DistributionSettingSupport;
import cn.lili.modules.goods.service.GoodsService;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.member.service.MemberService;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.system.entity.dto.DistributionRecruitSetting;
import cn.lili.modules.system.entity.dto.DistributionSetting;
import org.junit.jupiter.api.Test;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * 未配置招募方案时进度不应视为已达标。
 *
 * @author Mike
 * @date 2026-09-18
 */
class DistributionRecruitServiceImplConditionProgressTest {

    /**
     * 方案版本为 0（未配置招募）时，进度判定为未达标。
     */
    @Test
    void getConditionProgress_planVersionZero_notSatisfied() {
        DistributionSettingSupport settingSupport = mock(DistributionSettingSupport.class);
        DistributionSetting open = new DistributionSetting();
        open.setIsOpen(true);
        when(settingSupport.getSetting()).thenReturn(open);

        DistributionRecruitSettingSupport recruitSettingSupport = mock(DistributionRecruitSettingSupport.class);
        DistributionRecruitSetting setting = new DistributionRecruitSetting();
        setting.setPlanVersion(0);
        when(recruitSettingSupport.readSetting()).thenReturn(setting);

        DistributionRecruitServiceImpl service = new DistributionRecruitServiceImpl(
                recruitSettingSupport,
                settingSupport,
                mock(DistributionRecruitApplicationMapper.class),
                mock(DistributionMemberSupport.class),
                mock(DistributionCustomerRelationService.class),
                mock(DistributionParentBindSupport.class),
                mock(DistributionRecruitPendingTokenSupport.class),
                mock(MemberService.class),
                mock(OrderService.class),
                mock(OrderItemService.class),
                mock(GoodsService.class),
                mock(GoodsSkuService.class));

        DistributionRecruitConditionProgressVO progress = service.getConditionProgress("M1");
        assertThat(progress.getSatisfied()).isFalse();
    }
}
