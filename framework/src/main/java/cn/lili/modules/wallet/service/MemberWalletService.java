package cn.lili.modules.wallet.service;

import java.math.BigDecimal;


import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.wallet.entity.dos.MemberWallet;
import cn.lili.modules.wallet.entity.dto.MemberWalletUpdateDTO;
import cn.lili.modules.wallet.entity.vo.MemberWalletVO;
import com.baomidou.mybatisplus.extension.service.IService;

/**
 * 客户预存款业务层
 *
 * @author pikachu
 * @since 2020-02-25 14:10:16
 */
public interface MemberWalletService extends IService<MemberWallet> {

    /**
     * 查询客户的预存款
     *
     * @param memberId 客户id
     * @return 客户预存款VO
     */
    MemberWalletVO getMemberWallet(String memberId);

    /**
     * 增加用户预存款余额
     *
     * @param memberWalletUpdateDTO 变动模型
     * @return 返回增加结果    true:成功    false:失败
     */
    Boolean increase(MemberWalletUpdateDTO memberWalletUpdateDTO);

    /**
     * 从冻结金额到余额
     *
     * @param memberWalletUpdateDTO 变动模型
     * @return 返回冻结结果    true:成功    false:失败
     */
    Boolean increaseWithdrawal(MemberWalletUpdateDTO memberWalletUpdateDTO);

    /**
     * 扣减用户预存款余额
     *
     * @param memberWalletUpdateDTO 变动模型
     * @return 操作状态 true:成功    false:失败
     */
    Boolean reduce(MemberWalletUpdateDTO memberWalletUpdateDTO);

    /**
     * 提现扣减余额到冻结金额
     *
     * @param memberWalletUpdateDTO 变动模型
     * @return 操作状态 true:成功    false:失败
     */
    Boolean reduceWithdrawal(MemberWalletUpdateDTO memberWalletUpdateDTO);

    /**
     * 提现扣减冻结金额
     *
     * @param memberWalletUpdateDTO 变动模型
     * @return 操作状态
     */
    Boolean reduceFrozen(MemberWalletUpdateDTO memberWalletUpdateDTO);

    /**
     * 设置支付密码
     *
     * @param member   客户id
     * @param password 支付密码
     */
    void setMemberWalletPassword(Member member, String password);

    /**
     * 检查当前客户是否设置过预存款密码
     *
     * @return 操作状态
     */
    Boolean checkPassword();

    /**
     * 客户注册添加客户余额钱包
     *
     * @param memberId   客户id
     * @param memberName 客户名称
     * @return 操作结果
     */
    MemberWallet save(String memberId, String memberName);

    /**
     * 用户提现
     *
     * @param price 提现金额
     * @param realName 真实姓名
     * @param connectNumber 第三方账号
     * @return 是否提现成功
     */
    Boolean applyWithdrawal(BigDecimal price, String realName, String connectNumber);

    /**
     * 提现公共方法
     *
     * @param withdrawApplyId 客户零钱提现Id
     */
    void withdrawal(String withdrawApplyId);

    /**
     * 根据客户ID获取钱包DO
     *
     * @param memberId 客户ID
     * @return 钱包信息（若不存在返回 null）
     */
    MemberWallet getMemberWalletDO(String memberId);

}
