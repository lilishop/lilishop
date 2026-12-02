package cn.lili.modules.member.service;


import cn.lili.common.vo.PageVO;
import cn.lili.modules.member.entity.dos.MemberReceipt;
import cn.lili.modules.member.entity.vo.MemberReceiptAddVO;
import cn.lili.modules.member.entity.vo.MemberReceiptVO;
import com.baomidou.mybatisplus.core.metadata.IPage;


/**
 * 客户发票业务层
 *
 * @author Chopper
 * @since 2021-03-29 14:10:16
 */
public interface MemberReceiptService {

    /**
     * 查询客户发票列表
     *
     * @param memberReceiptVO 客户发票信息
     * @param pageVO          分页信息
     * @return 客户发票分页
     */
    IPage<MemberReceipt> getPage(MemberReceiptVO memberReceiptVO, PageVO pageVO);

    /**
     * 添加客户发票信息
     *
     * @param memberReceiptAddVO 客户发票信息
     * @param memberId           客户ID
     * @return 操作状态
     */
    Boolean addMemberReceipt(MemberReceiptAddVO memberReceiptAddVO, String memberId);

    /**
     * 修改客户发票信息
     *
     * @param memberReceiptAddVO 客户发票信息
     * @param memberId           客户ID
     * @return 操作状态
     */
    Boolean editMemberReceipt(MemberReceiptAddVO memberReceiptAddVO, String memberId);

    /**
     * 删除客户发票信息
     *
     * @param id 发票ID
     * @return 操作状态
     */
    Boolean deleteMemberReceipt(String id);

}