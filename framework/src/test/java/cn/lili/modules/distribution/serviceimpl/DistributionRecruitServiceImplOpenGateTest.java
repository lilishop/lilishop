package cn.lili.modules.distribution.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.modules.distribution.entity.dto.DistributionRecruitApplyDTO;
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
import cn.lili.modules.system.entity.dto.DistributionSetting;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.when;

/**
 * 分销总闸 isOpen：与通道 22009/22010 分开，只断言 22000。
 * 
 * @author Mike
 * @date 2026-09-13
 */
class DistributionRecruitServiceImplOpenGateTest {

    /**
     * 验证分销关闭时提交申请返回分销关闭错误。
     */
    @Test
    void submitApplication_throwsDistributionCloseWhenIsOpenFalse() {
        DistributionRecruitServiceImpl service = newClosedDistributionService();

        AuthUser user = new AuthUser();
        user.setId("M1");
        try (MockedStatic<UserContext> userContext = mockStatic(UserContext.class)) {
            userContext.when(UserContext::getCurrentUser).thenReturn(user);

            assertThatThrownBy(() -> service.submitApplication(new DistributionRecruitApplyDTO()))
                    .isInstanceOf(ServiceException.class)
                    .satisfies(ex -> assertCloseCode((ServiceException) ex));
        }
    }

    /**
     * 验证分销关闭时获取招募页面返回关闭错误。
     */
    @Test
    void getRecruitPage_throwsDistributionCloseWhenIsOpenFalse() {
        DistributionRecruitServiceImpl service = newClosedDistributionService();

        assertThatThrownBy(service::getRecruitPage)
                .isInstanceOf(ServiceException.class)
                .satisfies(ex -> assertCloseCode((ServiceException) ex));
    }

    /**
     * 验证分销关闭时获取条件进度返回关闭错误。
     */
    @Test
    void getConditionProgress_throwsDistributionCloseWhenIsOpenFalse() {
        DistributionRecruitServiceImpl service = newClosedDistributionService();

        assertThatThrownBy(() -> service.getConditionProgress("M1"))
                .isInstanceOf(ServiceException.class)
                .satisfies(ex -> assertCloseCode((ServiceException) ex));
    }

    /**
     * 构造已关闭分销功能的招募服务实例。
     *
     * @return 待测服务
     */
    private static DistributionRecruitServiceImpl newClosedDistributionService() {
        DistributionSettingSupport settingSupport = mock(DistributionSettingSupport.class);
        DistributionSetting setting = new DistributionSetting();
        setting.setIsOpen(false);
        when(settingSupport.getSetting()).thenReturn(setting);
        return new DistributionRecruitServiceImpl(
                mock(DistributionRecruitSettingSupport.class),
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
    }

    /**
     * 断言业务异常使用分销关闭错误码。
     *
     * @param ex 待校验异常
     */
    private static void assertCloseCode(ServiceException ex) {
        assertThat(ex.getResultCode()).isEqualTo(ResultCode.DISTRIBUTION_CLOSE);
        assertThat(ex.getResultCode()).isNotEqualTo(ResultCode.DISTRIBUTION_RETREATED);
        assertThat(ex.getResultCode()).isNotEqualTo(ResultCode.DISTRIBUTION_ONLINE_ENTRY_CLOSED);
    }
}
