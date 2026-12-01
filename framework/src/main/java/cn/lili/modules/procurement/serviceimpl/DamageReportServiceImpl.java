package cn.lili.modules.procurement.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.OperationalJudgment;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.common.utils.SnowFlake;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.dto.GoodsSkuStockDTO;
import cn.lili.modules.goods.entity.enums.GoodsStockTypeEnum;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.procurement.entity.dos.DamageReport;
import cn.lili.modules.procurement.entity.dos.DamageReportItem;
import cn.lili.modules.procurement.entity.dto.DamageReportCreateDTO;
import cn.lili.modules.procurement.entity.dto.DamageReportItemDTO;
import cn.lili.modules.procurement.entity.enums.DamageReportStatusEnum;
import cn.lili.modules.procurement.mapper.DamageReportMapper;
import cn.lili.modules.procurement.service.DamageReportItemService;
import cn.lili.modules.procurement.service.DamageReportService;
import cn.lili.modules.stock.entity.dto.StockFlowContext;
import cn.lili.modules.stock.entity.enums.StockFlowTypeEnum;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

/**
 * 报损单业务实现
 * 实现报损单生命周期操作及库存扣减
 *
 * @author Bulbasaur
 * @since 2025-12-18
 */
@Service
@RequiredArgsConstructor
public class DamageReportServiceImpl implements DamageReportService {

    /** 报损单数据访问层 */
    private final DamageReportMapper damageReportMapper;
    /** 报损单明细服务 */
    private final DamageReportItemService damageReportItemService;
    /** 商品 SKU 服务 */
    private final GoodsSkuService goodsSkuService;

    @Override
    public DamageReport getById(String id) {
        return damageReportMapper.selectById(id);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public DamageReport create(DamageReportCreateDTO dto) {
        AuthUser currentUser = Objects.requireNonNull(UserContext.getCurrentUser());
        DamageReport report = new DamageReport();
        report.setSn(SnowFlake.createStr("DR"));
        report.setStoreId(currentUser.getStoreId());
        report.setMakerId(currentUser.getClerkId());
        report.setMakerName(currentUser.getUsername());
        report.setStatus(DamageReportStatusEnum.DRAFT.name());
        report.setDamageDate(dto.getDamageDate() != null ? dto.getDamageDate() : new Date());
        report.setDamageReasonId(dto.getDamageReasonId());
        report.setRemark(dto.getRemark());
        report.setEvidence(dto.getEvidence());
        int totalQty = 0;
        BigDecimal totalAmount = BigDecimal.ZERO;
        damageReportMapper.insert(report);
        List<DamageReportItem> items = new ArrayList<>();
        if (dto.getItems() != null) {
            for (DamageReportItemDTO it : dto.getItems()) {
                DamageReportItem item = new DamageReportItem();
                item.setReportId(report.getId());
                item.setGoodsId(it.getGoodsId());
                item.setSkuId(it.getSkuId());
                item.setGoodsName(resolveGoodsName(it.getGoodsName(), it.getSkuId()));
                int quantity = it.getQuantity() != null ? it.getQuantity() : 0;
                item.setQuantity(quantity);
                BigDecimal unitPrice = it.getUnitPrice() != null ? it.getUnitPrice() : BigDecimal.ZERO;
                item.setUnitPrice(unitPrice);
                BigDecimal amount = CurrencyUtil.mulDecimal(unitPrice, BigDecimal.valueOf(quantity)).setScale(2, RoundingMode.HALF_UP);
                item.setAmount(amount);
                totalQty += quantity;
                totalAmount = CurrencyUtil.addMoney(totalAmount, amount);
                items.add(item);
            }
            damageReportItemService.saveBatch(items);
        }
        report.setTotalQuantity(totalQty);
        report.setTotalAmount(totalAmount);
        damageReportMapper.updateById(report);
        return report;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public DamageReport submit(String id) {
        DamageReport report = OperationalJudgment.judgment(damageReportMapper.selectById(id));
        if (!DamageReportStatusEnum.DRAFT.name().equals(report.getStatus())) {
            throw new ServiceException(ResultCode.PARAMS_ERROR);
        }
        report.setStatus(DamageReportStatusEnum.SUBMITTED.name());
        damageReportMapper.updateById(report);
        return report;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public DamageReport approve(String id) {
        DamageReport report = OperationalJudgment.judgment(damageReportMapper.selectById(id));
        if (!DamageReportStatusEnum.SUBMITTED.name().equals(report.getStatus())) {
            throw new ServiceException(ResultCode.PARAMS_ERROR);
        }
        fillAuditor(report);
        report.setStatus(DamageReportStatusEnum.APPROVED.name());
        damageReportMapper.updateById(report);
        return report;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public DamageReport reject(String id, String remark) {
        DamageReport report = OperationalJudgment.judgment(damageReportMapper.selectById(id));
        if (!DamageReportStatusEnum.SUBMITTED.name().equals(report.getStatus())) {
            throw new ServiceException(ResultCode.PARAMS_ERROR);
        }
        fillAuditor(report);
        report.setRemark(remark);
        report.setStatus(DamageReportStatusEnum.REJECTED.name());
        damageReportMapper.updateById(report);
        return report;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public DamageReport cancel(String id) {
        DamageReport report = OperationalJudgment.judgment(damageReportMapper.selectById(id));
        if (DamageReportStatusEnum.COMPLETED.name().equals(report.getStatus())) {
            throw new ServiceException(ResultCode.PARAMS_ERROR);
        }
        report.setStatus(DamageReportStatusEnum.CANCELLED.name());
        damageReportMapper.updateById(report);
        return report;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public DamageReport complete(String id) {
        DamageReport report = OperationalJudgment.judgment(damageReportMapper.selectById(id));
        if (!DamageReportStatusEnum.APPROVED.name().equals(report.getStatus())) {
            throw new ServiceException(ResultCode.PARAMS_ERROR);
        }
        deductStock(report.getId());
        report.setStatus(DamageReportStatusEnum.COMPLETED.name());
        damageReportMapper.updateById(report);
        return report;
    }

    @Override
    public IPage<DamageReport> pageByCondition(PageVO pageVO, String storeId, String status, Date startDate, Date endDate) {
        QueryWrapper<DamageReport> qw = buildQueryWrapper(storeId, status, startDate, endDate, true);
        qw.orderByDesc("create_time");
        return damageReportMapper.selectPage(PageUtil.initPage(pageVO), qw);
    }

    @Override
    public Map<String, Long> statusCount(String storeId, Date startDate, Date endDate) {
        QueryWrapper<DamageReport> qw = buildQueryWrapper(storeId, null, startDate, endDate, false);
        qw.select("status", "COUNT(1) AS cnt");
        qw.groupBy("status");
        List<Map<String, Object>> rows = damageReportMapper.selectMaps(qw);
        Map<String, Long> result = new HashMap<>();
        for (Map<String, Object> row : rows) {
            Object status = row.get("status");
            Object cnt = row.get("cnt");
            if (status != null && cnt != null) {
                result.put(status.toString(), ((Number) cnt).longValue());
            }
        }
        return result;
    }

    /**
     * 按报损明细校验并扣减 SKU 库存，同时记录报损出库流水
     *
     * @param reportId 报损单ID
     */
    private void deductStock(String reportId) {
        List<DamageReportItem> items = damageReportItemService.listByReportId(reportId);
        if (items == null || items.isEmpty()) {
            throw new ServiceException(ResultCode.PARAMS_ERROR);
        }
        List<GoodsSkuStockDTO> stockDTOS = new ArrayList<>();
        for (DamageReportItem item : items) {
            if (item.getQuantity() == null || item.getQuantity() <= 0) {
                throw new ServiceException(ResultCode.PARAMS_ERROR);
            }
            if (CharSequenceUtil.isEmpty(item.getSkuId())) {
                throw new ServiceException(ResultCode.PARAMS_ERROR);
            }
            Integer currentStock = goodsSkuService.getStock(item.getSkuId());
            if (currentStock == null || currentStock < item.getQuantity()) {
                throw new ServiceException(ResultCode.GOODS_SKU_QUANTITY_NOT_ENOUGH);
            }
            GoodsSku goodsSku = goodsSkuService.getGoodsSkuByIdFromCache(item.getSkuId());
            if (goodsSku == null) {
                throw new ServiceException(ResultCode.GOODS_NOT_EXIST);
            }
            GoodsSkuStockDTO dto = new GoodsSkuStockDTO();
            dto.setGoodsId(CharSequenceUtil.isNotEmpty(item.getGoodsId()) ? item.getGoodsId() : goodsSku.getGoodsId());
            dto.setSkuId(item.getSkuId());
            dto.setQuantity(item.getQuantity());
            dto.setType(GoodsStockTypeEnum.SUB.name());
            stockDTOS.add(dto);
        }
        DamageReport report = damageReportMapper.selectById(reportId);
        String sn = report != null ? report.getSn() : reportId;
        String operator = report != null && CharSequenceUtil.isNotEmpty(report.getAuditorName()) ? report.getAuditorName() : "system";
        goodsSkuService.updateStocksByType(stockDTOS, StockFlowContext.of(
                StockFlowTypeEnum.DAMAGE,
                sn,
                operator,
                "商品报损出库"
        ));
    }

    /**
     * 构造报损单条件查询包装器
     *
     * @param storeId       店铺ID
     * @param status        报损单状态
     * @param startDate     开始时间
     * @param endDate       结束时间
     * @param includeStatus 是否附加状态筛选条件
     * @return 查询包装器
     */
    private QueryWrapper<DamageReport> buildQueryWrapper(String storeId, String status, Date startDate, Date endDate, boolean includeStatus) {
        QueryWrapper<DamageReport> qw = new QueryWrapper<>();
        if (storeId != null && !storeId.isEmpty()) {
            qw.eq("store_id", storeId);
        }
        if (includeStatus && status != null && !status.isEmpty()) {
            qw.eq("status", status);
        }
        if (startDate != null && endDate != null) {
            qw.between("create_time", startDate, endDate);
        }
        return qw;
    }

    /**
     * 解析商品名称，入参为空时从 SKU 缓存兜底获取
     *
     * @param goodsName 入参商品名称
     * @param skuId     商品 SKU ID
     * @return 商品名称
     */
    private String resolveGoodsName(String goodsName, String skuId) {
        if (CharSequenceUtil.isNotEmpty(goodsName)) {
            return goodsName;
        }
        if (CharSequenceUtil.isEmpty(skuId)) {
            return null;
        }
        GoodsSku sku = goodsSkuService.getGoodsSkuByIdFromCache(skuId);
        return sku != null ? sku.getGoodsName() : null;
    }

    /**
     * 回填报损单审核人及审核时间
     *
     * @param report 报损单
     */
    private void fillAuditor(DamageReport report) {
        AuthUser user = UserContext.getCurrentUser();
        if (user != null) {
            report.setAuditorId(user.getClerkId());
            report.setAuditorName(user.getUsername());
        }
        report.setAuditTime(new Date());
    }
}
