package cn.lili.controller.manager.payment;

import cn.lili.common.enums.ResultUtil;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.payment.entity.vo.PaymentSuccessGoodsVO;
import cn.lili.modules.payment.support.PaymentSuccessSettings;
import cn.lili.modules.system.entity.dto.PaymentSuccessSetting;
import cn.hutool.json.JSONUtil;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import org.springframework.web.bind.annotation.*;

import java.util.List;
import java.util.Set;

/**
 * 管理端支付成功页选品回显接口；保存配置沿用系统设置入口及统一校验。
 *
 * @author Bulbasaur
 * @since 2026-11-18
 */
@RestController
@RequiredArgsConstructor
@Tag(name = "管理端,支付成功页")
@RequestMapping("/manager/payment/success-page")
public class PaymentSuccessPageManagerController {
    private final PaymentSuccessSettings settings;

    /**
     * 返回已配置选品的安全摘要，供后台按原顺序回显及标记失效项。
     * @return 已选商品摘要
     */
    @GetMapping("/goods")
    @Operation(summary = "支付成功页已选商品")
    public ResultMessage<List<PaymentSuccessGoodsVO>> goods() {
        return ResultUtil.data(settings.selectedGoods());
    }

    /**
     * 按尚未保存的选品规则预览，不写配置、不模拟订单资格，也不触发推广。
     * @param config 当前表单配置，推广部分不参与预览校验
     * @return 当前规则对应的安全商品列表
     */
    @PostMapping("/preview")
    @Operation(summary = "预览支付成功页推荐商品")
    public ResultMessage<List<PaymentSuccessGoodsVO>> preview(@RequestBody PaymentSuccessSetting config) {
        config.setPromotionEnabled(false);
        String normalized = settings.normalizePreview(JSONUtil.toJsonStr(config));
        return ResultUtil.data(settings.recommend(JSONUtil.toBean(normalized, PaymentSuccessSetting.class), Set.of()));
    }
}
