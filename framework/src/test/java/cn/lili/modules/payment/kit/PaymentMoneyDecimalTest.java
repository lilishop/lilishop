package cn.lili.modules.payment.kit;

import cn.lili.cache.config.redis.FastJsonRedisSerializer;
import cn.lili.modules.order.order.entity.vo.PaymentLog;
import cn.lili.modules.payment.kit.dto.PaymentQueryResult;
import cn.lili.modules.payment.kit.dto.PaymentSuccessParams;
import cn.lili.modules.payment.kit.params.dto.CashierParam;
import org.junit.jupiter.api.Test;
import tools.jackson.databind.json.JsonMapper;

import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 收银金额、渠道通知及支付日志展示的历史缓存与JSON数字协议兼容回归。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class PaymentMoneyDecimalTest {

    /** 历史Double类型数字可直接读为十进制，缺失或null沿用原值，不在传输对象中补零。 */
    @Test
    void readsLegacyCashierNotificationQueryAndLogAmounts() {
        CashierParam cashier = (CashierParam) legacy("cn.lili.modules.payment.kit.params.dto.CashierParam", "\"price\":0.29D,\"walletValue\":0.10D");
        PaymentSuccessParams success = (PaymentSuccessParams) legacy("cn.lili.modules.payment.kit.dto.PaymentSuccessParams", "\"price\":0.29D");
        PaymentQueryResult query = (PaymentQueryResult) legacy("cn.lili.modules.payment.kit.dto.PaymentQueryResult", "\"totalAmount\":0.29D");
        PaymentLog log = (PaymentLog) legacy("cn.lili.modules.order.order.entity.vo.PaymentLog", "\"flowPrice\":0.29D");
        assertThat(cashier.getPrice()).isEqualByComparingTo("0.29");
        assertThat(cashier.getWalletValue()).isEqualByComparingTo("0.10");
        assertThat(success.getPrice()).isEqualByComparingTo("0.29");
        assertThat(query.getTotalAmount()).isEqualByComparingTo("0.29");
        assertThat(log.getFlowPrice()).isEqualByComparingTo("0.29");
        assertThat(((CashierParam) legacy("cn.lili.modules.payment.kit.params.dto.CashierParam", "\"price\":null")).getPrice()).isNull();
        assertThat(new PaymentSuccessParams().getPrice()).isNull();
    }

    /** API仍使用JSON数字，同时保持服务端高精度值；该样本不代表数据库金额上限。 */
    @Test
    void retainsExactAmountAsJsonNumber() {
        JsonMapper mapper = JsonMapper.builder().build();
        CashierParam cashier = new CashierParam();
        cashier.setPrice(new BigDecimal("90071992547409.91"));
        String json = mapper.writeValueAsString(cashier);
        assertThat(mapper.readTree(json).get("price").isNumber()).isTrue();
        assertThat(mapper.readValue(json, CashierParam.class).getPrice()).isEqualByComparingTo(cashier.getPrice());
    }

    /**
     * 读取带历史Double后缀的真实序列化格式。
     * @param type 缓存对象类型全名
     * @param fields 历史JSON字段
     * @return 反序列化后的对象
     */
    private Object legacy(String type, String fields) {
        String json = "{\"@type\":\"" + type + "\"," + fields + "}";
        return new FastJsonRedisSerializer<>(Object.class).deserialize(json.getBytes(StandardCharsets.UTF_8));
    }
}
