package cn.lili.modules.wallet.entity.dos;

import java.math.BigDecimal;

import cn.lili.mybatis.BaseEntity;
import com.baomidou.mybatisplus.annotation.TableName;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;


/**
 * 客户预存款
 *
 * @author pikachu
 * @since 2020-02-25 14:10:16
 */
@Data
@EqualsAndHashCode(callSuper = false)
@TableName("li_member_wallet")
@Schema(description = "客户预存款")
public class MemberWallet extends BaseEntity {

    private static final long serialVersionUID = 1L;

    @Schema(description = "客户用户名")
    private String memberName;

    @Schema(description = "客户ID")
    private String memberId;

    @Schema(description = "客户预存款，单位元")
    private BigDecimal memberWallet;

    @Schema(description = "客户预存款冻结金额,提现使用，单位元")
    private BigDecimal memberFrozenWallet;

    @Schema(description = "预存款密码")
    private String walletPassword;

}
