package cn.lili.modules.order.order.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.order.order.entity.dos.Receipt;
import cn.lili.modules.order.order.entity.dto.OrderReceiptDTO;
import cn.lili.modules.order.order.entity.dto.ReceiptInvoicingDTO;
import cn.lili.modules.order.order.entity.dto.ReceiptSearchParams;
import cn.lili.modules.order.order.mapper.ReceiptMapper;
import cn.lili.modules.order.order.service.ReceiptService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.Collection;

/**
 * 发票业务层实现
 *
 * @author Bulbasaur
 * @since 2020/11/17 7:38 下午
 */
@Service
@RequiredArgsConstructor
public class ReceiptServiceImpl implements ReceiptService {

    /** 发票数据访问层 */
    private final ReceiptMapper receiptMapper;

    @Override
    public Receipt getById(String id) {
        return receiptMapper.selectById(id);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean saveBatch(Collection<Receipt> entities) {
        if (entities == null || entities.isEmpty()) {
            return true;
        }
        for (Receipt entity : entities) {
            receiptMapper.insert(entity);
        }
        return true;
    }

    @Override
    public boolean updateById(Receipt entity) {
        return receiptMapper.updateById(entity) > 0;
    }

    @Override
    public boolean update(Wrapper<Receipt> updateWrapper) {
        return receiptMapper.update(null, updateWrapper) > 0;
    }

    @Override
    public IPage<OrderReceiptDTO> getReceiptData(ReceiptSearchParams searchParams, PageVO pageVO) {
        return receiptMapper.getReceipt(PageUtil.initPage(pageVO), searchParams.wrapper());
    }

    @Override
    public Receipt getByOrderSn(String orderSn) {
        LambdaQueryWrapper<Receipt> lambdaQueryWrapper = Wrappers.lambdaQuery();
        lambdaQueryWrapper.eq(Receipt::getOrderSn, orderSn);
        return receiptMapper.selectOne(lambdaQueryWrapper);
    }

    @Override
    public Receipt getDetail(String id) {
        return receiptMapper.selectById(id);
    }

    @Override
    public Receipt saveReceipt(Receipt receipt) {
        LambdaQueryWrapper<Receipt> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.eq(Receipt::getReceiptTitle, receipt.getReceiptTitle());
        queryWrapper.eq(Receipt::getMemberId, receipt.getMemberId());
        if (receipt.getId() != null) {
            queryWrapper.ne(Receipt::getId, receipt.getId());
        }
        if (receiptMapper.selectOne(queryWrapper) == null) {
            receiptMapper.insert(receipt);
            return receipt;
        }
        return null;
    }

    @Override
    public Receipt invoicing(String receiptId, ReceiptInvoicingDTO receiptInvoicingDTO) {
        // 根据id查询发票信息
        Receipt receipt = receiptMapper.selectById(receiptId);
        if (receipt != null) {
            if (receiptInvoicingDTO == null || receiptInvoicingDTO.getInvoiceAddress() == null || receiptInvoicingDTO.getInvoiceAddress().trim().isEmpty()) {
                throw new ServiceException(ResultCode.PARAMS_ERROR);
            }
            receipt.setInvoiceAddress(receiptInvoicingDTO.getInvoiceAddress().trim());
            receipt.setReceiptStatus(1);
            receiptMapper.updateById(receipt);
            return receipt;
        }
        throw new ServiceException(ResultCode.USER_RECEIPT_NOT_EXIST);
    }
}
