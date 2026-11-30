package cn.lili.modules.order.order.support;

import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.order.order.entity.vo.OrderSimpleVO;
import cn.lili.modules.order.order.mapper.OrderMapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.springframework.security.authentication.UsernamePasswordAuthenticationToken;
import org.springframework.security.core.context.SecurityContextHolder;

import java.util.List;

import static org.assertj.core.api.Assertions.*;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 微信订单入口查询单元测试，覆盖身份边界、精确归属条件及合并支付不截断。
 * 使用模拟 Mapper 检查参数化查询，不代表真实数据库或HTTP鉴权验收。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
class PaymentOrderQueryTest {
    private final OrderMapper mapper = mock(OrderMapper.class);
    private final OrderQuerySupport support = new OrderQuerySupport(null, null, null, null, null);

    /** 清理线程身份，避免测试之间共享会员状态。 */
    @AfterEach
    void clearIdentity() {
        SecurityContextHolder.clearContext();
    }

    /** 匿名或后台身份不得凭支付单号读取买家订单。 */
    @Test
    void rejectsAnonymousAndManager() {
        assertThatThrownBy(() -> support.queryBuyerByPaymentNo("P123", mapper)).isInstanceOf(ServiceException.class);
        authenticate(UserEnums.MANAGER, "member-1");
        assertThatThrownBy(() -> support.queryBuyerByPaymentNo("P123", mapper)).isInstanceOf(ServiceException.class);
        verifyNoInteractions(mapper);
    }

    /** 缺失会员ID的身份不得退化成无归属条件的查询。 */
    @Test
    void rejectsIdentityWithoutMemberId() {
        authenticate(UserEnums.MEMBER, "");
        assertThatThrownBy(() -> support.queryBuyerByPaymentNo("P123", mapper)).isInstanceOf(ServiceException.class);
        verifyNoInteractions(mapper);
    }

    /** 空单号与超长单号必须在服务层拒绝，不依赖前端校验。 */
    @Test
    void rejectsInvalidPaymentNumbers() {
        authenticate(UserEnums.MEMBER, "member-1");
        for (String value : new String[]{null, "", "   ", "1".repeat(33)}) {
            assertThatThrownBy(() -> support.queryBuyerByPaymentNo(value, mapper)).isInstanceOf(ServiceException.class);
        }
        verifyNoInteractions(mapper);
    }

    /** 会员、渠道、删除标记与支付单号均精确绑定，特殊字符不得形成模糊匹配或SQL。 */
    @Test
    void enforcesExactMemberAndPaymentScope() {
        authenticate(UserEnums.MEMBER, "member-1");
        when(mapper.queryBuyerByParams(any(), any())).thenAnswer(invocation -> {
            IPage<OrderSimpleVO> page = invocation.getArgument(0);
            QueryWrapper<OrderSimpleVO> wrapper = invocation.getArgument(1);
            assertThat(page.getSize()).isNegative();
            assertThat(page.searchCount()).isFalse();
            assertThat(wrapper.getSqlSegment())
                    .contains("o.member_id =", "o.pay_order_no =", "o.delete_flag =", "o.payment_method =", "GROUP BY o.id")
                    .doesNotContain("LIKE", "P%' OR 1=1", "o.pay_status", "o.order_status");
            assertThat(wrapper.getParamNameValuePairs().values())
                    .containsExactlyInAnyOrder("member-1", false, "P%' OR 1=1", "WECHAT");
            return page;
        });
        assertThat(support.queryBuyerByPaymentNo("P%' OR 1=1", mapper)).isEmpty();
    }

    /** 单笔结果保留商城订单sn供入口跳转，而不是返回支付单号作为订单号。 */
    @Test
    void returnsSingleOrder() {
        authenticate(UserEnums.MEMBER, "member-1");
        OrderSimpleVO order = new OrderSimpleVO();
        order.setSn("O1");
        Page<OrderSimpleVO> page = new Page<>();
        page.setRecords(List.of(order));
        when(mapper.queryBuyerByParams(any(), any())).thenReturn(page);
        assertThat(support.queryBuyerByPaymentNo("P1", mapper)).containsExactly(order);
    }

    /** 多笔结果完整返回，不能只取第一笔或以默认分页误判。 */
    @Test
    void returnsAllCombinedOrders() {
        authenticate(UserEnums.MEMBER, "member-1");
        OrderSimpleVO first = new OrderSimpleVO(), second = new OrderSimpleVO();
        first.setSn("O1");
        second.setSn("O2");
        Page<OrderSimpleVO> page = new Page<>();
        page.setRecords(List.of(first, second));
        when(mapper.queryBuyerByParams(any(), any())).thenReturn(page);
        assertThat(support.queryBuyerByPaymentNo("P1", mapper)).containsExactly(first, second);
    }

    /** 无匹配记录统一返回空列表，不暴露单号是否属于其他会员。 */
    @Test
    void returnsEmptyForNoVisibleOrder() {
        authenticate(UserEnums.MEMBER, "member-1");
        when(mapper.queryBuyerByParams(any(), any())).thenReturn(new Page<OrderSimpleVO>());
        assertThat(support.queryBuyerByPaymentNo("unknown", mapper)).isEmpty();
    }

    /** 设置经过认证过滤器处理后的会员身份，仅替换安全上下文输入。 */
    private void authenticate(UserEnums role, String memberId) {
        AuthUser user = new AuthUser();
        user.setId(memberId);
        user.setRole(role);
        UsernamePasswordAuthenticationToken authentication = new UsernamePasswordAuthenticationToken("test", "unused");
        authentication.setDetails(user);
        SecurityContextHolder.getContext().setAuthentication(authentication);
    }
}
