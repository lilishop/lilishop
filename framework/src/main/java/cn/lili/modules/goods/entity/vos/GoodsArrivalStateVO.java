package cn.lili.modules.goods.entity.vos;

import io.swagger.v3.oas.annotations.media.Schema;

/**
 * 买家当前 SKU 的登记状态，不暴露其他会员和渠道内部任务信息。
 * @author Bulbasaur
 * @since 2026-11-22
 * @param registered 是否存在本人的有效登记
 */
public record GoodsArrivalStateVO(@Schema(description = "当前会员是否有本 SKU 的有效登记") boolean registered) { }
