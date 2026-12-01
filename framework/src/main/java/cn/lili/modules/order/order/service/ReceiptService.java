package cn.lili.modules.order.order.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.order.order.entity.dos.Receipt;
import cn.lili.modules.order.order.entity.dto.OrderReceiptDTO;
import cn.lili.modules.order.order.entity.dto.ReceiptInvoicingDTO;
import cn.lili.modules.order.order.entity.dto.ReceiptSearchParams;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.Collection;

/**
 * 发票业务层
 *
 * @author Bulbasaur
 * @since 2020/11/17 7:37 下午
 */
public interface ReceiptService {

    /**
     * 根据主键查询发票
     *
     * @param id 主键ID
     * @return 发票信息
     */
    Receipt getById(String id);

    /**
     * 批量保存发票记录
     *
     * @param entities 发票集合
     * @return 是否保存成功
     */
    boolean saveBatch(Collection<Receipt> entities);

    /**
     * 按主键更新发票记录
     *
     * @param entity 发票实体
     * @return 是否更新成功
     */
    boolean updateById(Receipt entity);

    /**
     * 按条件更新发票记录
     *
     * @param updateWrapper 更新条件
     * @return 是否更新成功
     */
    boolean update(Wrapper<Receipt> updateWrapper);

    /**
     * 根据条件获取发票信息列表
     *
     * @param searchParams 发票查询参数
     * @param pageVO       分页参数
     * @return 发票信息列表
     */
    IPage<OrderReceiptDTO> getReceiptData(ReceiptSearchParams searchParams, PageVO pageVO);

    /**
     * 根据订单编号获取发票信息
     *
     * @param orderSn 订单编号
     * @return 发票
     */
    Receipt getByOrderSn(String orderSn);

    /**
     * 获取发票详情
     *
     * @param id 发票id
     * @return 发票详情
     */
    Receipt getDetail(String id);

    /**
     * 保存发票
     *
     * @param receipt 发票信息
     * @return 是否保存成功
     */
    Receipt saveReceipt(Receipt receipt);

    /**
     * 开具发票
     *
     * @param receiptId           发票id
     * @param receiptInvoicingDTO 开票参数
     * @return 发票信息
     */
    Receipt invoicing(String receiptId, ReceiptInvoicingDTO receiptInvoicingDTO);
}
