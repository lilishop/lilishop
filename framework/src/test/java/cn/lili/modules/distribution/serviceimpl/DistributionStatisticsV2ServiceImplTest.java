package cn.lili.modules.distribution.serviceimpl;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.distribution.entity.dos.Distribution;
import cn.lili.modules.distribution.entity.dto.DistributionStatisticsQueryParams;
import cn.lili.modules.distribution.entity.vos.DistributionBehaviorDataVO;
import cn.lili.modules.distribution.entity.vos.DistributionGoodsDataVO;
import cn.lili.modules.distribution.entity.vos.DistributionOverviewV2VO;
import cn.lili.modules.distribution.mapper.DistributionMapper;
import cn.lili.modules.distribution.mapper.DistributionStatisticsV2Mapper;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.service.MemberService;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.util.List;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyCollection;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.ArgumentMatchers.notNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * 分销统计 V2 服务单元测试，验证 SQL 聚合委托、批量防 N+1 组装及商品转化率零除保护。
 *
 * @author Bulbasaur
 * @since 2026-12-02
 */
class DistributionStatisticsV2ServiceImplTest {

    /** 分销员数据访问层模拟对象 */
    private DistributionMapper distributionMapper;

    /** 分销统计 V2 聚合数据访问层模拟对象 */
    private DistributionStatisticsV2Mapper statisticsV2Mapper;

    /** 会员服务模拟对象 */
    private MemberService memberService;

    /** 被测分销统计 V2 服务 */
    private DistributionStatisticsV2ServiceImpl service;

    @BeforeEach
    void setUp() {
        distributionMapper = mock(DistributionMapper.class);
        statisticsV2Mapper = mock(DistributionStatisticsV2Mapper.class);
        memberService = mock(MemberService.class);
        service = new DistributionStatisticsV2ServiceImpl(distributionMapper, statisticsV2Mapper, memberService);
    }

    /**
     * 验证概览接口全部通过聚合查询汇总，且空聚合结果安全降级为零值。
     */
    @Test
    void overviewAggregatesMetricsAndHandlesNullResults() {
        when(statisticsV2Mapper.countDistributors(eq("PASS"), isNull(), isNull())).thenReturn(12L);
        when(statisticsV2Mapper.countSubDistributors(isNull(), isNull())).thenReturn(5L);
        when(statisticsV2Mapper.countDistributors(eq("PASS"), notNull(), notNull())).thenReturn(2L);
        when(statisticsV2Mapper.countSubDistributors(notNull(), notNull())).thenReturn(null);
        when(statisticsV2Mapper.sumNetCommission(eq("REFUND"), isNull(), isNull())).thenReturn(new BigDecimal("188.50"));
        when(statisticsV2Mapper.sumNetCommission(eq("REFUND"), notNull(), notNull())).thenReturn(null);
        when(statisticsV2Mapper.selectOrderSalesOverview(eq("REFUND"), isNull(), isNull()))
                .thenReturn(Map.of("salesAmount", new BigDecimal("2500.00"), "paidCustomerCount", 18L));
        when(statisticsV2Mapper.selectOrderSalesOverview(eq("REFUND"), notNull(), notNull())).thenReturn(null);
        when(statisticsV2Mapper.countTotalShareVisits()).thenReturn(99L);

        DistributionOverviewV2VO vo = service.overview(new DistributionStatisticsQueryParams());

        assertThat(vo.getTotalDistributorCount()).isEqualTo(12L);
        assertThat(vo.getTotalSubDistributorCount()).isEqualTo(5L);
        assertThat(vo.getTodayNewDistributorCount()).isEqualTo(2L);
        assertThat(vo.getTodayNewSubDistributorCount()).isZero();
        assertThat(vo.getTotalCommissionAmount()).isEqualByComparingTo("188.50");
        assertThat(vo.getTodayCommissionAmount()).isEqualByComparingTo("0");
        assertThat(vo.getTotalSalesAmount()).isEqualByComparingTo("2500.00");
        assertThat(vo.getTotalPaidCustomerCount()).isEqualTo(18L);
        assertThat(vo.getTodaySalesAmount()).isEqualByComparingTo("0");
        assertThat(vo.getTodayPaidCustomerCount()).isZero();
        assertThat(vo.getTotalShareVisitorCount()).isEqualTo(99L);
    }

    /**
     * 验证行为分页使用批量聚合与批量会员查询，消除 N+1 循环查询。
     */
    @Test
    void behaviorDataPageBatchesMetricsWithoutNPlusOne() {
        Distribution d1 = new Distribution();
        d1.setId("dist-1");
        d1.setMemberId("mem-1");
        d1.setValidSalesAmount(new BigDecimal("300.00"));
        d1.setValidCustomerCount(3);
        d1.setInviteCount(1);

        Distribution d2 = new Distribution();
        d2.setId("dist-2");
        d2.setMemberId("mem-2");

        Page<Distribution> rawPage = new Page<>(1, 10, 2);
        rawPage.setRecords(List.of(d1, d2));
        when(distributionMapper.selectPage(any(), any())).thenReturn(rawPage);
        when(statisticsV2Mapper.aggregateShareByDistributions(eq(List.of("dist-1", "dist-2")), isNull(), isNull()))
                .thenReturn(List.of(Map.of("distributionId", "dist-1", "shareCount", 7L, "sharedGoodsCount", 4L)));
        when(statisticsV2Mapper.aggregateVisitByDistributions(eq(List.of("dist-1", "dist-2")), isNull(), isNull()))
                .thenReturn(List.of(Map.of("distributionId", "dist-1", "shareVisitorCount", 5L, "shareVisitCount", 9L)));

        Member m1 = new Member();
        m1.setId("mem-1");
        m1.setNickName("张三");
        m1.setMobile("13800000001");
        when(memberService.listByIds(eq(List.of("mem-1", "mem-2")))).thenReturn(List.of(m1));

        PageVO pageVO = new PageVO();
        pageVO.setPageNumber(1);
        pageVO.setPageSize(10);
        IPage<DistributionBehaviorDataVO> result = service.behaviorDataPage(new DistributionStatisticsQueryParams(), pageVO);

        assertThat(result.getRecords()).hasSize(2);
        DistributionBehaviorDataVO first = result.getRecords().get(0);
        assertThat(first.getNickname()).isEqualTo("张三");
        assertThat(first.getMobile()).isEqualTo("13800000001");
        assertThat(first.getShareCount()).isEqualTo(7L);
        assertThat(first.getSharedGoodsCount()).isEqualTo(4L);
        assertThat(first.getShareVisitorCount()).isEqualTo(5L);
        assertThat(first.getShareVisitCount()).isEqualTo(9L);

        DistributionBehaviorDataVO second = result.getRecords().get(1);
        assertThat(second.getShareCount()).isZero();
        assertThat(second.getNewSalesAmount()).isEqualByComparingTo("0");

        verify(statisticsV2Mapper, times(1)).aggregateShareByDistributions(anyCollection(), any(), any());
        verify(statisticsV2Mapper, times(1)).aggregateVisitByDistributions(anyCollection(), any(), any());
        verify(memberService, times(1)).listByIds(anyCollection());
    }

    /**
     * 验证空分页时直接短路返回，不触发额外批量聚合查询。
     */
    @Test
    void behaviorDataPageShortCircuitsOnEmptyPage() {
        Page<Distribution> emptyPage = new Page<>(1, 10, 0);
        emptyPage.setRecords(List.of());
        when(distributionMapper.selectPage(any(), any())).thenReturn(emptyPage);

        PageVO pageVO = new PageVO();
        pageVO.setPageNumber(1);
        pageVO.setPageSize(10);
        IPage<DistributionBehaviorDataVO> result = service.behaviorDataPage(new DistributionStatisticsQueryParams(), pageVO);

        assertThat(result.getRecords()).isEmpty();
        verifyNoInteractions(statisticsV2Mapper, memberService);
    }

    /**
     * 验证商品统计分页回填真实成交额、佣金、商品名兜底与转化率，并在 0 访客时安全返回 0。
     */
    @Test
    void goodsDataPagePopulatesMetricsAndGuardsZeroVisitors() {
        DistributionGoodsDataVO g1 = new DistributionGoodsDataVO();
        g1.setGoodsId("g-1");
        g1.setGoodsName(null);
        g1.setShareCount(10L);
        g1.setShareDistributorCount(3L);

        DistributionGoodsDataVO g2 = new DistributionGoodsDataVO();
        g2.setGoodsId("g-2");
        g2.setGoodsName("测试商品2");
        g2.setShareCount(4L);
        g2.setShareDistributorCount(2L);

        Page<DistributionGoodsDataVO> sharePage = new Page<>(1, 10, 2);
        sharePage.setRecords(List.of(g1, g2));
        when(statisticsV2Mapper.selectGoodsSharePage(any(), isNull(), isNull(), isNull())).thenReturn(sharePage);
        when(statisticsV2Mapper.aggregateVisitByGoodsIds(eq(List.of("g-1", "g-2")), isNull(), isNull()))
                .thenReturn(List.of(Map.of("goodsId", "g-1", "visitVisitorCount", 8L)));
        when(statisticsV2Mapper.aggregateOrderMetricsByGoodsIds(eq(List.of("g-1", "g-2")), eq("REFUND"), isNull(), isNull()))
                .thenReturn(List.of(Map.of(
                        "goodsId", "g-1",
                        "goodsName", "订单兜底商品名",
                        "dealAmount", new BigDecimal("600.00"),
                        "commissionAmount", new BigDecimal("42.50"),
                        "paidBuyerCount", 2L)));

        PageVO pageVO = new PageVO();
        pageVO.setPageNumber(1);
        pageVO.setPageSize(10);
        IPage<DistributionGoodsDataVO> result = service.goodsDataPage(new DistributionStatisticsQueryParams(), pageVO);

        assertThat(result.getRecords()).hasSize(2);
        DistributionGoodsDataVO first = result.getRecords().get(0);
        assertThat(first.getGoodsName()).isEqualTo("订单兜底商品名");
        assertThat(first.getVisitVisitorCount()).isEqualTo(8L);
        assertThat(first.getDealAmount()).isEqualByComparingTo("600.00");
        assertThat(first.getCommissionAmount()).isEqualByComparingTo("42.50");
        assertThat(first.getVisitConversionRate()).isEqualByComparingTo("0.2500");

        DistributionGoodsDataVO second = result.getRecords().get(1);
        assertThat(second.getGoodsName()).isEqualTo("测试商品2");
        assertThat(second.getVisitVisitorCount()).isZero();
        assertThat(second.getDealAmount()).isEqualByComparingTo("0");
        assertThat(second.getCommissionAmount()).isEqualByComparingTo("0");
        assertThat(second.getVisitConversionRate()).isEqualByComparingTo("0");
    }
}
