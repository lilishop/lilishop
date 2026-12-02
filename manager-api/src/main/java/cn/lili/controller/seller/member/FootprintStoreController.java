package cn.lili.controller.seller.member;

import cn.lili.common.enums.ResultUtil;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.member.entity.dto.FootPrintQueryParams;
import cn.lili.modules.member.service.FootprintService;
import cn.lili.modules.search.entity.dos.GoodsIndex;
import com.baomidou.mybatisplus.core.metadata.IPage;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

/**
 * 商家端,浏览历史接口
 *
 * @author chc
 * @since 2022/6/2114:46
 */
@RestController
@Tag(name = "商家端,浏览历史接口")
@RequestMapping("/store/member/footprint")
@RequiredArgsConstructor
public class FootprintStoreController {

    /** 客户浏览足迹服务 */
    private final FootprintService footprintService;

    @Operation(summary = "分页获取")
    @GetMapping
    public ResultMessage<IPage<GoodsIndex>> getByPage(FootPrintQueryParams params) {
        return ResultUtil.data(footprintService.footPrintPage(params));
    }
}
