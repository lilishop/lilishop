package cn.lili.modules.order.order.serviceimpl;

import cn.hutool.json.JSONUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.message.entity.dos.MemberMessage;
import cn.lili.modules.message.entity.enums.MessageStatusEnum;
import cn.lili.modules.message.serviceimpl.MemberMessageServiceImpl;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderComplaint;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dos.OrderPackage;
import cn.lili.modules.order.order.entity.dto.OrderComplaintDTO;
import cn.lili.modules.order.order.entity.vo.OrderDetailVO;
import cn.lili.modules.order.order.entity.vo.OrderInfoVO;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.WithdrawalSetting;
import cn.lili.modules.system.entity.dto.payment.WechatPaymentSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import cn.lili.modules.wallet.entity.dos.MemberWithdrawApply;
import cn.lili.modules.wallet.entity.vo.WechatTransferInfoVO;
import cn.lili.modules.wallet.serviceimpl.MemberWithdrawApplyServiceImpl;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import cn.lili.common.utils.JsonUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.Collections;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 买家与商家业务服务层越权防护单元测试，覆盖包裹物流、站内信、交易投诉及提现转账参数的底层归属校验。
 *
 * @author Bulbasaur
 * @since 2026-11-11
 */
class BuyerServiceIdorSecurityTest {

    private static final String BUYER_ID = "buyer-1";
    private static final String OTHER_BUYER_ID = "buyer-2";
    private static final String ORDER_SN = "SN-1001";
    private static final String MESSAGE_ID = "msg-1001";
    private static final String WITHDRAW_APPLY_ID = "apply-1001";
    private static final String CURRENT_STORE_ID = "store-1";
    private static final String OTHER_STORE_ID = "store-2";

    private OrderPackageServiceImpl orderPackageService;
    private OrderMapper orderMapper;

    private cn.lili.modules.message.mapper.MemberMessageMapper memberMessageMapper;
    private MemberMessageServiceImpl memberMessageService;

    private cn.lili.modules.order.order.mapper.OrderComplaintMapper orderComplaintMapper;
    private OrderComplaintServiceImpl orderComplaintService;
    private OrderService orderService;
    private OrderItemService orderItemService;

    private cn.lili.modules.wallet.mapper.MemberWithdrawApplyMapper memberWithdrawApplyMapper;
    private MemberWithdrawApplyServiceImpl memberWithdrawApplyService;
    private SettingService settingService;

    private MockedStatic<UserContext> userContextMock;

    @BeforeAll
    static void initEntityCache() {
        MapperBuilderAssistant assistant = new MapperBuilderAssistant(new MybatisConfiguration(), "");
        TableInfoHelper.initTableInfo(assistant, OrderPackage.class);
        TableInfoHelper.initTableInfo(assistant, Order.class);
        TableInfoHelper.initTableInfo(assistant, MemberMessage.class);
        TableInfoHelper.initTableInfo(assistant, OrderComplaint.class);
        TableInfoHelper.initTableInfo(assistant, MemberWithdrawApply.class);
    }

    @BeforeEach
    void setUp() {
        AuthUser user = new AuthUser();
        user.setId(BUYER_ID);
        user.setUsername("testBuyer");
        user.setRole(UserEnums.MEMBER);

        userContextMock = mockStatic(UserContext.class);
        userContextMock.when(UserContext::getCurrentUser).thenReturn(user);

        orderMapper = mock(OrderMapper.class);
        orderPackageService = spy(new OrderPackageServiceImpl(null, null, null, orderMapper));

        memberMessageMapper = mock(cn.lili.modules.message.mapper.MemberMessageMapper.class);
        memberMessageService = new MemberMessageServiceImpl(memberMessageMapper);

        orderComplaintMapper = mock(cn.lili.modules.order.order.mapper.OrderComplaintMapper.class);
        orderService = mock(OrderService.class);
        orderItemService = mock(OrderItemService.class);
        orderComplaintService = spy(new OrderComplaintServiceImpl(orderComplaintMapper, orderService, orderItemService, null, null));

        memberWithdrawApplyMapper = mock(cn.lili.modules.wallet.mapper.MemberWithdrawApplyMapper.class);
        settingService = mock(SettingService.class);
        memberWithdrawApplyService = new MemberWithdrawApplyServiceImpl(
                memberWithdrawApplyMapper,
                mock(cn.lili.modules.wallet.service.MemberWalletService.class),
                settingService,
                mock(cn.lili.modules.payment.kit.PaymentTransferSupport.class),
                mock(cn.lili.modules.wallet.event.WalletWithdrawalMessagePublisher.class));
    }

    @AfterEach
    void tearDown() {
        if (userContextMock != null) {
            userContextMock.close();
        }
    }

    @Test
    void getOrderPackageVOListOtherBuyerThrowsAuthorityError() {
        Order otherOrder = new Order();
        otherOrder.setSn(ORDER_SN);
        otherOrder.setMemberId(OTHER_BUYER_ID);
        when(orderMapper.selectOne(any(Wrapper.class))).thenReturn(otherOrder);

        ServiceException ex = assertThrows(ServiceException.class,
                () -> orderPackageService.getOrderPackageVOList(ORDER_SN));
        assertThat(ex.getResultCode()).isEqualTo(ResultCode.USER_AUTHORITY_ERROR);
    }

    @Test
    void getOrderPackageVOListOtherStoreThrowsAuthorityError() {
        AuthUser storeUser = new AuthUser();
        storeUser.setId("store-user-1");
        storeUser.setStoreId(CURRENT_STORE_ID);
        storeUser.setRole(UserEnums.STORE);
        userContextMock.when(UserContext::getCurrentUser).thenReturn(storeUser);

        Order otherOrder = new Order();
        otherOrder.setSn(ORDER_SN);
        otherOrder.setStoreId(OTHER_STORE_ID);
        when(orderMapper.selectOne(any(Wrapper.class))).thenReturn(otherOrder);

        ServiceException ex = assertThrows(ServiceException.class,
                () -> orderPackageService.getOrderPackageVOList(ORDER_SN));
        assertThat(ex.getResultCode()).isEqualTo(ResultCode.USER_AUTHORITY_ERROR);
    }

    @Test
    void editStatusOtherMemberMessageThrowsAuthorityError() {
        MemberMessage otherMsg = new MemberMessage();
        otherMsg.setId(MESSAGE_ID);
        otherMsg.setMemberId(OTHER_BUYER_ID);
        when(memberMessageMapper.selectById(MESSAGE_ID)).thenReturn(otherMsg);

        ServiceException ex = assertThrows(ServiceException.class,
                () -> memberMessageService.editStatus(MessageStatusEnum.ALREADY_READY.name(), MESSAGE_ID));
        assertThat(ex.getResultCode()).isEqualTo(ResultCode.USER_AUTHORITY_ERROR);
        verify(memberMessageMapper, never()).updateById(any(MemberMessage.class));
    }

    @Test
    void deleteMessageOtherMemberMessageThrowsAuthorityError() {
        MemberMessage otherMsg = new MemberMessage();
        otherMsg.setId(MESSAGE_ID);
        otherMsg.setMemberId(OTHER_BUYER_ID);
        when(memberMessageMapper.selectById(MESSAGE_ID)).thenReturn(otherMsg);

        ServiceException ex = assertThrows(ServiceException.class,
                () -> memberMessageService.deleteMessage(MESSAGE_ID));
        assertThat(ex.getResultCode()).isEqualTo(ResultCode.USER_AUTHORITY_ERROR);
        verify(memberMessageMapper, never()).deleteById(any(MemberMessage.class));
    }

    /** 售后单归属校验必须在服务层拒绝其他买家。 */
    @Test
    void addOrderComplainOtherAfterSaleThrowsAuthorityError() {
        cn.lili.modules.order.aftersale.mapper.AfterSaleMapper mapper = mock(cn.lili.modules.order.aftersale.mapper.AfterSaleMapper.class);
        ReflectionTestUtils.setField(orderComplaintService, "afterSaleMapper", mapper);
        cn.lili.modules.order.aftersale.entity.dos.AfterSale afterSale = new cn.lili.modules.order.aftersale.entity.dos.AfterSale();
        afterSale.setMemberId(OTHER_BUYER_ID);
        when(mapper.selectOne(any())).thenReturn(afterSale);
        OrderComplaintDTO dto = new OrderComplaintDTO();
        dto.setAfterSaleSn("AS-1");
        ServiceException ex = assertThrows(ServiceException.class, () -> orderComplaintService.addOrderComplain(dto));
        assertThat(ex.getResultCode()).isEqualTo(ResultCode.USER_AUTHORITY_ERROR);
        verify(orderComplaintMapper, never()).insert(any(OrderComplaint.class));
    }

    @Test
    void getWechatTransferInfoOtherMemberThrowsAuthorityError() {
        MemberWithdrawApply otherApply = new MemberWithdrawApply();
        otherApply.setId(WITHDRAW_APPLY_ID);
        otherApply.setMemberId(OTHER_BUYER_ID);
        when(memberWithdrawApplyMapper.selectById(WITHDRAW_APPLY_ID)).thenReturn(otherApply);

        ServiceException ex = assertThrows(ServiceException.class,
                () -> memberWithdrawApplyService.getWechatTransferInfo(WITHDRAW_APPLY_ID));
        assertThat(ex.getResultCode()).isEqualTo(ResultCode.USER_AUTHORITY_ERROR);
    }

    @Test
    void getWechatTransferInfoNotExistThrowsWalletApplyError() {
        when(memberWithdrawApplyMapper.selectById(WITHDRAW_APPLY_ID)).thenReturn(null);

        ServiceException ex = assertThrows(ServiceException.class,
                () -> memberWithdrawApplyService.getWechatTransferInfo(WITHDRAW_APPLY_ID));
        assertThat(ex.getResultCode()).isEqualTo(ResultCode.WALLET_APPLY_ERROR);
    }

    @Test
    void getWechatTransferInfoOwnMemberSuccess() {
        MemberWithdrawApply ownApply = new MemberWithdrawApply();
        ownApply.setId(WITHDRAW_APPLY_ID);
        ownApply.setMemberId(BUYER_ID);
        ownApply.setWechatPackage("wx-package-test");
        when(memberWithdrawApplyMapper.selectById(WITHDRAW_APPLY_ID)).thenReturn(ownApply);

        WithdrawalSetting withdrawalSetting = new WithdrawalSetting();
        withdrawalSetting.setWechatAppId("wx-app-123");
        Setting settingWithdrawal = new Setting();
        settingWithdrawal.setSettingValue(JsonUtil.toJson(withdrawalSetting));
        when(settingService.get(SettingEnum.WITHDRAWAL_SETTING.name())).thenReturn(settingWithdrawal);

        WechatPaymentSetting wechatPaymentSetting = new WechatPaymentSetting();
        wechatPaymentSetting.setMchId("mch-888");
        Setting settingPayment = new Setting();
        settingPayment.setSettingValue(JSONUtil.toJsonStr(wechatPaymentSetting));
        when(settingService.get(SettingEnum.WECHAT_PAYMENT.name())).thenReturn(settingPayment);

        WechatTransferInfoVO vo = memberWithdrawApplyService.getWechatTransferInfo(WITHDRAW_APPLY_ID);
        assertThat(vo).isNotNull();
        assertThat(vo.getAppId()).isEqualTo("wx-app-123");
        assertThat(vo.getMchId()).isEqualTo("mch-888");
        assertThat(vo.getWechatPackage()).isEqualTo("wx-package-test");
    }
}
