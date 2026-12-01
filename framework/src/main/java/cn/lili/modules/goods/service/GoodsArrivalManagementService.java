package cn.lili.modules.goods.service;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.entity.dto.GoodsArrivalSearchParams;
import cn.lili.modules.goods.entity.vos.GoodsArrivalRecordVO;
import cn.lili.modules.goods.entity.vos.GoodsArrivalSummaryVO;
import cn.lili.modules.goods.mapper.GoodsArrivalManagementMapper;
import cn.lili.modules.goods.mapper.GoodsArrivalRegistrationMapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.Set;

/**
 * 运营与商家共用缺货登记查询，商家店铺从会话强制限定；补货复用既有幂等库存与通知服务。
 *
 * @author Bulbasaur
 * @since 2026-11-23
 */
@Service
@RequiredArgsConstructor
public class GoodsArrivalManagementService {

    /** 缺货登记管理统计数据访问 */
    private final GoodsArrivalManagementMapper mapper;

    /** 缺货登记记录数据访问 */
    private final GoodsArrivalRegistrationMapper registrations;

    /** 到货通知与补货服务 */
    private final GoodsArrivalNoticeService notices;

    /**
     * 平台按所选店铺查看SKU汇总。
     *
     * @param query 平台筛选条件
     * @return 汇总分页
     */
    public IPage<GoodsArrivalSummaryVO> managerSummary(GoodsArrivalSearchParams query) {
        validate(query);
        return mapper.summary(page(query), query, trim(query.getStoreId()), false);
    }

    /**
     * 只查看当前店铺仍有有效待提醒登记的SKU，客户端不能关闭待处理过滤或扩大店铺范围。
     * 站内信成功后登记退出有效状态，SKU在没有其他待提醒会员时移出；失败/等待重试仍保留。
     *
     * @param query   筛选条件
     * @param storeId 服务端当前店铺
     * @return 汇总分页
     */
    public IPage<GoodsArrivalSummaryVO> storeSummary(GoodsArrivalSearchParams query, String storeId) {
        requireStore(storeId);
        validate(query);
        return mapper.summary(page(query), query, storeId, true);
    }

    /**
     * 平台查看某SKU的脱敏登记结果。
     *
     * @param query 含SKU与可选登记状态
     * @return 记录分页
     */
    public IPage<GoodsArrivalRecordVO> managerRecords(GoodsArrivalSearchParams query) {
        validateRecords(query);
        return mapper.records(page(query), query, trim(query.getStoreId()));
    }

    /**
     * 商家查看本店SKU的脱敏登记结果，越权SKU返回空列表。
     *
     * @param query   含SKU与状态
     * @param storeId 服务端当前店铺
     * @return 记录分页
     */
    public IPage<GoodsArrivalRecordVO> storeRecords(GoodsArrivalSearchParams query, String storeId) {
        requireStore(storeId);
        validateRecords(query);
        return mapper.records(page(query), query, storeId);
    }

    /**
     * 商家主动补货，先锁SKU并校验归属，再复用持久幂等凭据和库存事务；校验失败不改变库存。
     *
     * @param skuId     SKU ID
     * @param quantity  增加的正整数库存
     * @param requestId 网络重试复用的请求ID
     * @param storeId   服务端当前店铺
     * @param operator  服务端当前操作人
     */
    @Transactional(rollbackFor = Exception.class)
    public void storeRestock(String skuId, Integer quantity, String requestId, String storeId, String operator) {
        requireStore(storeId);
        var sku = registrations.lockSku(skuId);
        if (sku == null || !storeId.equals(sku.getStoreId())) {
            throw new ServiceException("商品不存在或不属于当前店铺");
        }
        notices.restock(skuId, quantity, "STORE:" + storeId + ":" + operator, requestId);
    }

    /**
     * 平台补货直接复用已有服务校验和幂等能力。
     *
     * @param skuId     SKU ID
     * @param quantity  增加的整数数量
     * @param requestId 幂等请求ID
     * @param operator  服务端当前操作人
     */
    public void managerRestock(String skuId, Integer quantity, String requestId, String operator) {
        notices.restock(skuId, quantity, operator, requestId);
    }

    /**
     * 校验筛选枚举并规范空字符串，服务层同样拒绝非法状态。
     *
     * @param query 筛选条件
     */
    private void validate(GoodsArrivalSearchParams query) {
        if (query == null) {
            throw new ServiceException("查询条件不能为空");
        }
        query.setStatus(trim(query.getStatus()));
        query.setGoodsName(trim(query.getGoodsName()));
        query.setSkuId(trim(query.getSkuId()));
        if (query.getStatus() != null && !Set.of("WAITING", "PROCESSING", "NOTIFIED", "CANCELLED", "INVALID").contains(query.getStatus())) {
            throw new ServiceException("登记状态不合法");
        }
    }

    /**
     * 登记记录必须指定SKU，避免误返回全平台记录。
     *
     * @param query 查询条件
     */
    private void validateRecords(GoodsArrivalSearchParams query) {
        validate(query);
        if (query.getSkuId() == null) {
            throw new ServiceException("SKU不能为空");
        }
    }

    /**
     * 缺少店铺归属时拒绝，不能降级为平台查询。
     *
     * @param storeId 当前店铺
     */
    private void requireStore(String storeId) {
        if (trim(storeId) == null) {
            throw new ServiceException("当前账号没有有效店铺归属");
        }
    }

    /**
     * 固定排序和分页上限，聚合查询禁用自动简化COUNT以保留GROUP BY语义。
     *
     * @param query 分页参数
     * @return 安全分页
     */
    private <T> Page<T> page(GoodsArrivalSearchParams query) {
        long number = query.getPageNumber() == null ? 1 : Math.max(1, query.getPageNumber());
        long size = query.getPageSize() == null ? 10 : Math.max(1, Math.min(100, query.getPageSize()));
        Page<T> page = new Page<>(number, size);
        page.setOptimizeCountSql(false);
        return page;
    }

    /**
     * 将纯空白视为未筛选。
     *
     * @param value 输入
     * @return 规范值或空
     */
    private String trim(String value) {
        return value == null || value.isBlank() ? null : value.trim();
    }

}
