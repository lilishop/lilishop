package cn.lili.controller.wallet;

import cn.lili.common.enums.ResultUtil;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.order.trade.entity.vo.RechargeQueryVO;
import cn.lili.modules.wallet.entity.dos.Recharge;
import cn.lili.modules.wallet.service.RechargeService;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.Parameter;
import io.swagger.v3.oas.annotations.tags.Tag;

/**
 * 买家端,预存款充值记录接口
 *
 * @author pikachu
 * @since 2020/11/16 10:07 下午
 */
@RestController
@Tag(name = "买家端,预存款充值记录接口")
@RequestMapping("/buyer/wallet/recharge")
@RequiredArgsConstructor
public class RechargeBuyerController {

    /** 预存款充值服务 */
    private final RechargeService rechargeService;

    @Operation(description = "分页获取预存款充值记录")
    @Parameter(name = "page", description = "分页参数")
    @GetMapping
    public ResultMessage<IPage<Recharge>> getByPage(PageVO page) {
        //构建查询参数
        RechargeQueryVO rechargeQueryVO = new RechargeQueryVO();
        rechargeQueryVO.setMemberId(UserContext.requireCurrentUserId());
        //构建查询 返回数据
        IPage<Recharge> rechargePage = rechargeService.rechargePage(page, rechargeQueryVO);
        return ResultUtil.data(rechargePage);
    }
}
