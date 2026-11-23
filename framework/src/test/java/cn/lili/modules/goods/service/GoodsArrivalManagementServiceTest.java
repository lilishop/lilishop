package cn.lili.modules.goods.service;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.entity.dto.GoodsArrivalSearchParams;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.mapper.GoodsArrivalManagementMapper;
import cn.lili.modules.goods.mapper.GoodsArrivalRegistrationMapper;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;
import java.util.HashMap;
import java.util.Map;
import static org.assertj.core.api.Assertions.*;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

/**
 * 后台缺货登记权限与查询边界测试，验证强制店铺范围、补货归属及真实MyBatis动态SQL投影。
 * 不连接业务数据库，聚合结果和菜单重复执行仍需数据库集成验收。
 * @author Bulbasaur
 * @since 2026-11-23
 */
class GoodsArrivalManagementServiceTest {
    private GoodsArrivalManagementService service;
    private GoodsArrivalManagementMapper mapper;
    private GoodsArrivalRegistrationMapper registrations;
    private GoodsArrivalNoticeService notices;
    /** 装配查询和库存服务的模拟依赖。 */
    @BeforeEach void setUp() {
        service=new GoodsArrivalManagementService(); mapper=mock(GoodsArrivalManagementMapper.class);
        registrations=mock(GoodsArrivalRegistrationMapper.class);notices=mock(GoodsArrivalNoticeService.class);
        ReflectionTestUtils.setField(service,"mapper",mapper);ReflectionTestUtils.setField(service,"registrations",registrations);
        ReflectionTestUtils.setField(service,"notices",notices);
    }
    /** 商家伪造storeId不能扩大汇总或记录范围。 */
    @Test void sellerScopeAlwaysComesFromSession() {
        GoodsArrivalSearchParams query=new GoodsArrivalSearchParams();query.setStoreId("other-store");query.setSkuId("sku");
        service.storeSummary(query,"my-store");service.storeRecords(query,"my-store");
        verify(mapper).summary(any(),same(query),eq("my-store"),eq(true));
        verify(mapper).records(any(),same(query),eq("my-store"));
    }
    /** 缺少店铺会话时必须拒绝，不能返回平台数据。 */
    @Test void missingStoreFailsClosed() {
        assertThatThrownBy(()->service.storeSummary(new GoodsArrivalSearchParams()," ")).isInstanceOf(ServiceException.class);
        assertThatThrownBy(()->service.storeRecords(new GoodsArrivalSearchParams(),null)).isInstanceOf(ServiceException.class);
        verifyNoInteractions(mapper);
    }
    /** 平台店铺筛选有效，分页限制为最多100条且不简化聚合COUNT。 */
    @Test void managerScopeAndPaginationAreBounded() {
        GoodsArrivalSearchParams query=new GoodsArrivalSearchParams();query.setStoreId(" chosen ");query.setPageNumber(-1);query.setPageSize(9999);
        service.managerSummary(query);
        var page=org.mockito.ArgumentCaptor.forClass(Page.class);
        verify(mapper).summary(page.capture(),same(query),eq("chosen"),eq(false));
        assertThat(page.getValue().getSize()).isEqualTo(100);assertThat(page.getValue().getCurrent()).isEqualTo(1);
        assertThat(page.getValue().optimizeCountSql()).isFalse();
    }
    /** 非法状态或缺少SKU不能进入记录查询。 */
    @Test void invalidQueryDoesNotReachMapper() {
        GoodsArrivalSearchParams query=new GoodsArrivalSearchParams();query.setStatus("UNKNOWN_INPUT");
        assertThatThrownBy(()->service.managerSummary(query)).isInstanceOf(ServiceException.class);
        query.setStatus("");assertThatThrownBy(()->service.managerRecords(query)).isInstanceOf(ServiceException.class);
        verifyNoInteractions(mapper);
    }
    /** 跨店铺补货在调用库存服务之前被拒绝。 */
    @Test void sellerCannotRestockOtherStoreSku() {
        GoodsSku sku=new GoodsSku();sku.setStoreId("other");when(registrations.lockSku("sku")).thenReturn(sku);
        assertThatThrownBy(()->service.storeRestock("sku",5,"request","mine","operator")).isInstanceOf(ServiceException.class);
        verifyNoInteractions(notices);
    }
    /** 本店补货复用原幂等服务，不另写库存或发送通知逻辑。 */
    @Test void sellerRestockReusesExistingService() {
        GoodsSku sku=new GoodsSku();sku.setStoreId("mine");when(registrations.lockSku("sku")).thenReturn(sku);
        service.storeRestock("sku",5,"request","mine","operator");
        verify(notices).restock("sku",5,"STORE:mine:operator","request");
    }
    /** 真实动态SQL将店铺作为绑定参数，状态在HAVING中筛选而不改变人数统计口径。 */
    @Test void summarySqlBindsScopeAndPreservesPendingCounts() {
        MybatisConfiguration config=new MybatisConfiguration();config.addMapper(GoodsArrivalManagementMapper.class);
        GoodsArrivalSearchParams query=new GoodsArrivalSearchParams();query.setStatus("NOTIFIED");query.setGoodsName("x' OR 1=1 --");
        Map<String,Object> params=new HashMap<>();params.put("query",query);params.put("storeScope","my-store");params.put("pendingOnly",false);
        String sql=config.getMappedStatement(GoodsArrivalManagementMapper.class.getName()+".summary").getBoundSql(params).getSql().replaceAll("\\s+", " ");
        assertThat(sql).contains("s.store_id=?","COUNT(DISTINCT CASE WHEN r.active_slot=1","GROUP BY r.sku_id","HAVING SUM");
        assertThat(sql).doesNotContain("my-store","x' OR 1=1","NOTIFIED");
    }

    /** 商家筛选在聚合后执行，保留累计历史口径，且可和状态条件组合；运营选择店铺仍可查历史。 */
    @Test void onlySellerSummaryRequiresActivePendingRegistrations() {
        MybatisConfiguration config=new MybatisConfiguration();config.addMapper(GoodsArrivalManagementMapper.class);
        var statement=config.getMappedStatement(GoodsArrivalManagementMapper.class.getName()+".summary");
        for(String status:new String[]{null,"PROCESSING"}) {
            GoodsArrivalSearchParams query=new GoodsArrivalSearchParams();query.setStatus(status);
            for(boolean pendingOnly:new boolean[]{true,false}) {
                String sql=statement.getBoundSql(Map.of("query",query,"storeScope","same-store","pendingOnly",pendingOnly))
                        .getSql().replaceAll("\\s+"," ");
                assertThat(sql).contains("s.store_id=?","COUNT(*) registration_count",
                        "r.active_slot=1 AND r.status IN ('WAITING','PROCESSING')");
                if(pendingOnly) {
                    assertThat(sql).contains("GROUP BY r.sku_id HAVING pending_count>0");
                    if(status!=null)assertThat(sql).contains("AND SUM(CASE WHEN r.status=?");
                } else {
                    assertThat(sql).doesNotContain("pending_count>0");
                }
                assertThat(sql.substring(sql.indexOf("WHERE"),sql.indexOf("GROUP BY"))).doesNotContain("r.active_slot=1");
            }
        }
    }
    /** 记录SQL保留店铺约束且不返回会员、联系方式、授权模板和原始异常。 */
    @Test void recordSqlUsesSafeProjectionAndStoreBoundary() {
        MybatisConfiguration config=new MybatisConfiguration();config.addMapper(GoodsArrivalManagementMapper.class);
        GoodsArrivalSearchParams query=new GoodsArrivalSearchParams();query.setSkuId("other-sku");
        String sql=config.getMappedStatement(GoodsArrivalManagementMapper.class.getName()+".records")
                .getBoundSql(Map.of("query",query,"storeScope","mine")).getSql();
        assertThat(sql).contains("s.store_id=?","r.sku_id=?");
        assertThat(sql).doesNotContain("r.member_id","mp_template_code","notice_error","mp_error","other-sku","mine");
    }
}
