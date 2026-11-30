package cn.lili.modules.wallet.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.wallet.entity.dos.MemberWithdrawApply;
import cn.lili.modules.wallet.entity.vo.MemberWithdrawApplyQueryVO;
import cn.lili.modules.wallet.entity.vo.WechatTransferInfoVO;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.math.BigDecimal;

/**
 * 客户提现申请业务层
 * 统一承接提现申请、审核、打款执行、微信确认回调与查询全生命周期。
 *
 * @author pikachu
 * @since 2020-02-25 14:10:16
 */
public interface MemberWithdrawApplyService {

    /**
     * 根据申请ID查询提现申请记录
     *
     * @param id 提现申请ID
     * @return 提现申请记录，不存在时返回 null
     */
    MemberWithdrawApply getById(String id);

    /**
     * 客户发起余额提现申请并冻结对应余额
     *
     * @param price         提现金额（单位：元）
     * @param realName      真实姓名
     * @param connectNumber 第三方收款账号
     * @return 是否申请成功
     */
    Boolean applyWithdrawal(BigDecimal price, String realName, String connectNumber);

    /**
     * 执行审核通过后的第三方打款并推进提现申请状态
     *
     * @param withdrawApplyId 客户零钱提现申请ID
     */
    void withdrawal(String withdrawApplyId);

    /**
     * 平台审核提现申请，申请成功后直接推进至待打款
     *
     * @param applyId 审核id
     * @param result  审核结果
     * @param remark  备注
     * @return 操作状态
     */
    Boolean audit(String applyId, Boolean result, String remark);

    /**
     * 提现记录列表
     *
     * @param pageVO                     分页条件
     * @param memberWithdrawApplyQueryVO 提现记录查询条件
     * @return 提现记录分页
     */
    IPage<MemberWithdrawApply> getMemberWithdrawPage(PageVO pageVO, MemberWithdrawApplyQueryVO memberWithdrawApplyQueryVO);

    /**
     * 查询微信转账信息
     *
     * @param id 申请提现ID
     * @return 微信转账信息
     */
    WechatTransferInfoVO getWechatTransferInfo(String id);

    /**
     * 微信用户确认收款后的转账成功回调处理
     *
     * @param outBillNo 商户转账单号
     */
    void transferSuccess(String outBillNo);
}
