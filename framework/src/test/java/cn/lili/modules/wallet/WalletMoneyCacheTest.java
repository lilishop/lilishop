package cn.lili.modules.wallet;

import cn.lili.cache.config.redis.FastJsonRedisSerializer;
import cn.lili.modules.wallet.entity.dos.MemberWallet;
import cn.lili.modules.wallet.entity.dos.MemberWithdrawApply;
import cn.lili.modules.wallet.entity.dos.Recharge;
import cn.lili.modules.wallet.entity.dos.WalletLog;
import cn.lili.modules.wallet.entity.dto.MemberWalletUpdateDTO;
import cn.lili.modules.wallet.entity.dto.MemberWithdrawalMessage;
import cn.lili.modules.wallet.entity.vo.MemberWalletVO;
import org.junit.jupiter.api.Test;
import tools.jackson.databind.json.JsonMapper;

import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 钱包旧Double缓存、提现消息及API数字格式的十进制兼容回归。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class WalletMoneyCacheTest {

    /** 历史金额读取为BigDecimal，保留负流水与缺失余额，不将null账务数据默认为零。 */
    @Test
    void readsLegacyWalletRechargeLogsAndWithdrawalMessages() {
        MemberWallet wallet = (MemberWallet) legacy("dos.MemberWallet", "\"memberWallet\":0.29D,\"memberFrozenWallet\":0.10D");
        WalletLog log = (WalletLog) legacy("dos.WalletLog", "\"money\":-0.29D");
        Recharge recharge = (Recharge) legacy("dos.Recharge", "\"rechargeMoney\":0.29D");
        MemberWithdrawApply apply = (MemberWithdrawApply) legacy("dos.MemberWithdrawApply", "\"applyMoney\":0.29D");
        MemberWithdrawalMessage message = (MemberWithdrawalMessage) legacy("dto.MemberWithdrawalMessage", "\"price\":0.29D");
        MemberWalletVO view = (MemberWalletVO) legacy("vo.MemberWalletVO", "\"memberWallet\":0.29D");
        MemberWalletUpdateDTO change = (MemberWalletUpdateDTO) legacy("dto.MemberWalletUpdateDTO", "\"money\":0.29D");
        assertThat(wallet.getMemberWallet()).isEqualByComparingTo("0.29");
        assertThat(wallet.getMemberFrozenWallet()).isEqualByComparingTo("0.10");
        assertThat(log.getMoney()).isEqualByComparingTo("-0.29");
        assertThat(recharge.getRechargeMoney()).isEqualByComparingTo("0.29");
        assertThat(apply.getApplyMoney()).isEqualByComparingTo("0.29");
        assertThat(message.getPrice()).isEqualByComparingTo("0.29");
        assertThat(view.getMemberWallet()).isEqualByComparingTo("0.29");
        assertThat(change.getMoney()).isEqualByComparingTo("0.29");
        assertThat(new MemberWallet().getMemberWallet()).isNull();
    }

    /** 提现消息保持JSON数字及原分位；高精度样本不代表数据库允许的金额范围。 */
    @Test
    void preservesExactWithdrawalMessageMoneyAsJsonNumber() {
        MemberWithdrawalMessage message = new MemberWithdrawalMessage();
        message.setPrice(new BigDecimal("90071992547409.91"));
        JsonMapper mapper = JsonMapper.builder().build();
        String json = mapper.writeValueAsString(message);
        assertThat(mapper.readTree(json).get("price").isNumber()).isTrue();
        assertThat(mapper.readValue(json, MemberWithdrawalMessage.class).getPrice()).isEqualByComparingTo(message.getPrice());
    }

    /**
     * 读取真实历史类型后缀格式。
     * @param type 钱包包下对象类型
     * @param fields 历史JSON字段
     * @return 缓存对象
     */
    private Object legacy(String type, String fields) {
        String json = "{\"@type\":\"cn.lili.modules.wallet.entity." + type + "\"," + fields + "}";
        return new FastJsonRedisSerializer<>(Object.class).deserialize(json.getBytes(StandardCharsets.UTF_8));
    }
}
