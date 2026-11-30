package cn.lili.modules.wallet.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.order.trade.entity.vo.DepositQueryVO;
import cn.lili.modules.wallet.entity.dos.WalletLog;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;

/**
 * 钱包变动日志业务层
 *
 * @author pikachu
 * @since 2020-02-25 14:10:16
 */
public interface WalletLogService {

    /**
     * 保存钱包变动日志
     *
     * @param walletLog 钱包变动日志
     * @return 是否保存成功
     */
    boolean save(WalletLog walletLog);

    /**
     * 预存款充值日志记录
     *
     * @param page           分页数据
     * @param depositQueryVO 查询条件
     * @return 日志记录分页列表
     */
    IPage<WalletLog> depositLogPage(PageVO page, DepositQueryVO depositQueryVO);

    /**
     * 分页获取客户预存款变动日志
     *
     * @param memberId 客户ID
     * @param pageVO   分页参数
     * @return 日志分页
     */
    IPage<WalletLog> memberWalletLogPage(String memberId, PageVO pageVO);

    /**
     * 按条件统计钱包日志总数（供财务导出前置行数校验使用）
     *
     * @param wrapper 查询条件
     * @return 符合条件的记录总数
     */
    long countByQuery(LambdaQueryWrapper<WalletLog> wrapper);

    /**
     * 按条件分页查询钱包日志（供财务分批导出使用）
     *
     * @param page    分页对象
     * @param wrapper 查询条件
     * @return 钱包日志分页结果
     */
    IPage<WalletLog> pageByQuery(Page<WalletLog> page, LambdaQueryWrapper<WalletLog> wrapper);

}
