package cn.lili.modules.distribution.serviceimpl;

import cn.lili.modules.distribution.entity.dos.DistributionOrder;
import cn.lili.modules.distribution.entity.vos.DistributionOrderSearchParams;
import cn.lili.modules.distribution.mapper.DistributionOrderMapper;
import cn.lili.modules.distribution.service.DistributionRewardService;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.metadata.OrderItem;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 分销订单分页走 MP page，条件不带 do. 别名，无 sort 时默认按创建时间倒序。
 */
class DistributionOrderServiceImplPageTest {

    private DistributionOrderMapper distributionOrderMapper;
    private DistributionOrderServiceImpl service;

    /**
     * 初始化当前用例的模拟依赖及测试数据。
     */
    @BeforeEach
    void setUp() {
        distributionOrderMapper = mock(DistributionOrderMapper.class);
        service = new DistributionOrderServiceImpl(distributionOrderMapper, mock(DistributionRewardService.class));
        when(distributionOrderMapper.selectPage(any(IPage.class), any(Wrapper.class)))
                .thenReturn(new Page<DistributionOrder>());
    }

    /**
     * 验证分销订单分页使用无表别名条件及默认排序。
     */
    @Test
    void getDistributionOrderPageUsesUnaliasedWrapperAndDefaultSort() {
        DistributionOrderSearchParams params = new DistributionOrderSearchParams();
        params.setOrderSn("O2097203651776069632");

        service.getDistributionOrderPage(params);

        ArgumentCaptor<Page<DistributionOrder>> pageCaptor = ArgumentCaptor.forClass(Page.class);
        ArgumentCaptor<Wrapper<DistributionOrder>> wrapperCaptor = ArgumentCaptor.forClass(Wrapper.class);
        verify(distributionOrderMapper).selectPage(pageCaptor.capture(), wrapperCaptor.capture());

        assertThat(pageCaptor.getValue().orders())
                .anyMatch(item -> "create_time".equals(item.getColumn()) && !item.isAsc());
        String sqlSegment = wrapperCaptor.getValue().getSqlSegment();
        assertThat(sqlSegment).contains("order_sn");
        assertThat(sqlSegment).doesNotContain("do.");
    }

    /**
     * 验证分销订单分页保留请求指定的排序。
     */
    @Test
    void getDistributionOrderPageKeepsRequestedSort() {
        DistributionOrderSearchParams params = new DistributionOrderSearchParams();
        params.setSort("member_name");
        params.setOrder("asc");

        service.getDistributionOrderPage(params);

        ArgumentCaptor<Page<DistributionOrder>> pageCaptor = ArgumentCaptor.forClass(Page.class);
        verify(distributionOrderMapper).selectPage(pageCaptor.capture(), any(Wrapper.class));
        assertThat(pageCaptor.getValue().orders())
                .extracting(OrderItem::getColumn)
                .containsExactly("member_name");
        assertThat(pageCaptor.getValue().orders().get(0).isAsc()).isTrue();
    }
}
