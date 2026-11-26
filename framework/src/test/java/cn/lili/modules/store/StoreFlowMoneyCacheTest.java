package cn.lili.modules.store;

import cn.lili.cache.config.redis.FastJsonRedisSerializer;
import cn.lili.modules.order.order.entity.dos.StoreFlow;
import cn.lili.modules.order.order.entity.dto.StoreFlowProfitSharingDTO;
import cn.lili.modules.store.entity.dos.Bill;
import cn.lili.modules.store.entity.vos.BillListVO;
import org.junit.jupiter.api.Test;
import tools.jackson.databind.json.JsonMapper;

import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 店铺流水与结算单旧Double缓存、分账JSON及API数字格式的十进制兼容回归。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class StoreFlowMoneyCacheTest {

    /** 历史Double缓存数据反序列化为BigDecimal，保留原有分位数值。 */
    @Test
    void readsLegacyStoreFlowAndBillCache() {
        StoreFlow flow = (StoreFlow) legacy("order.order.entity.dos.StoreFlow",
                "\"finalPrice\":90.00D,\"billPrice\":91.50D,\"settlementBasePrice\":98.00D,\"commissionPrice\":4.50D");
        Bill bill = (Bill) legacy("store.entity.dos.Bill",
                "\"orderPrice\":1000.00D,\"refundPrice\":100.00D,\"billPrice\":850.50D");
        BillListVO listVO = (BillListVO) legacy("store.entity.vos.BillListVO",
                "\"billPrice\":850.50D");
        StoreFlowProfitSharingDTO sharing = (StoreFlowProfitSharingDTO) legacy("order.order.entity.dto.StoreFlowProfitSharingDTO",
                "\"storePrice\":91.50D,\"platformPrice\":4.50D");

        assertThat(flow.getFinalPrice()).isEqualByComparingTo("90.00");
        assertThat(flow.getBillPrice()).isEqualByComparingTo("91.50");
        assertThat(flow.getSettlementBasePrice()).isEqualByComparingTo("98.00");
        assertThat(flow.getCommissionPrice()).isEqualByComparingTo("4.50");

        assertThat(bill.getOrderPrice()).isEqualByComparingTo("1000.00");
        assertThat(bill.getRefundPrice()).isEqualByComparingTo("100.00");
        assertThat(bill.getBillPrice()).isEqualByComparingTo("850.50");

        assertThat(listVO.getBillPrice()).isEqualByComparingTo("850.50");

        assertThat(sharing.getStorePrice()).isEqualByComparingTo("91.50");
        assertThat(sharing.getPlatformPrice()).isEqualByComparingTo("4.50");
    }

    /** 结算单金额保持JSON数字格式输出，高精度样本不代表数据库允许的金额范围。 */
    @Test
    void preservesExactBillPriceAsJsonNumber() {
        Bill bill = new Bill();
        bill.setBillPrice(new BigDecimal("90071992547409.91"));
        JsonMapper mapper = JsonMapper.builder().build();
        String json = mapper.writeValueAsString(bill);
        assertThat(mapper.readTree(json).get("billPrice").isNumber()).isTrue();
        assertThat(mapper.readValue(json, Bill.class).getBillPrice()).isEqualByComparingTo(bill.getBillPrice());
    }

    /**
     * 读取历史带类型元数据JSON。
     *
     * @param type 模块路径下的类型名
     * @param fields 字段键值对
     * @return 反序列化对象
     */
    private Object legacy(String type, String fields) {
        String json = "{\"@type\":\"cn.lili.modules." + type + "\"," + fields + "}";
        return new FastJsonRedisSerializer<>(Object.class).deserialize(json.getBytes(StandardCharsets.UTF_8));
    }
}
