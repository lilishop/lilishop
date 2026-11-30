package cn.lili.controller.manager.member;

import cn.lili.common.enums.ResultUtil;
import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.goods.entity.dto.GoodsSearchParams;
import cn.lili.modules.member.service.PaidMemberService;
import cn.lili.modules.system.entity.dto.PaidMemberSetting;
import lombok.RequiredArgsConstructor;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.PutMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RequestParam;
import org.springframework.web.bind.annotation.RestController;

import java.util.List;

/**
 * 平台付费会员配置、订单与资源查询接口。
 *
 * @author Bulbasaur
 * @since 2026-11-04
 */
@RestController
@RequestMapping("/manager/member/paid")
@RequiredArgsConstructor
public class PaidMemberManagerController {

    private final PaidMemberService paidMemberService;

    /** 获取付费会员配置。 */
    @GetMapping("/config")
    public ResultMessage<?> config() {
        return ResultUtil.data(paidMemberService.config());
    }

    /** 保存付费会员配置。 */
    @PutMapping("/config")
    public ResultMessage<?> save(@RequestBody PaidMemberSetting config) {
        paidMemberService.saveConfig(config);
        return ResultUtil.success();
    }

    /** 分页查询付费会员开通记录。 */
    @GetMapping("/orders")
    public ResultMessage<?> orders(String memberId, String keyword, String status, PageVO page) {
        return ResultUtil.data(paidMemberService.page(memberId, keyword, status, page));
    }

    /** 批量查询店铺或 SKU 回显资源。 */
    @GetMapping("/resources")
    public ResultMessage<?> resources(String type, @RequestParam List<String> ids) {
        return ResultUtil.data(paidMemberService.resources(type, ids));
    }

    /** 按店铺范围分页查询可参与付费会员折扣的零售实物 SKU。 */
    @GetMapping("/discount-skus")
    public ResultMessage<?> discountSkus(String storeScope,
                                         @RequestParam(required = false) List<String> storeIds,
                                         GoodsSearchParams params) {
        return ResultUtil.data(paidMemberService.discountSkus(storeScope, storeIds, params));
    }

    /** 批量导入校验 SKU 编码并返回展示信息。 */
    @PostMapping("/sku-import")
    public ResultMessage<?> importSkus(@RequestBody List<String> codes) {
        return ResultUtil.data(paidMemberService.importSkus(codes));
    }
}
