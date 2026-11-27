package cn.lili.modules.payment.support;

import cn.hutool.core.text.CharSequenceUtil;
import cn.hutool.json.JSONUtil;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.dto.GoodsSkuDTO;
import cn.lili.modules.goods.mapper.CategoryMapper;
import cn.lili.modules.goods.mapper.GoodsSkuMapper;
import cn.lili.modules.page.entity.dos.PageData;
import cn.lili.modules.page.mapper.PageDataMapper;
import cn.lili.modules.page.mapper.ArticleMapper;
import cn.lili.modules.payment.entity.vo.PaymentSuccessGoodsVO;
import cn.lili.modules.payment.entity.vo.PaymentSuccessPromotionVO;
import cn.lili.modules.promotion.entity.dos.CouponActivity;
import cn.lili.modules.promotion.mapper.CouponActivityMapper;
import cn.lili.modules.promotion.support.SkuPromotionQuerySupport;
import cn.lili.modules.store.mapper.StoreMapper;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.PaymentSuccessSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import jakarta.validation.Validator;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;

import java.net.URI;
import java.util.*;

/**
 * 支付成功页配置校验与商品查询公共能力。通用配置接口和专用读取共用本组件；
 * 买家仅获得安全字段，手动顺序不自动补货，自动选品在SQL中去重并过滤失效商品。
 *
 * @author Bulbasaur
 * @since 2026-11-18
 */
@Component
@RequiredArgsConstructor
public class PaymentSuccessSettings {
    private final SettingService settingService;
    private final Validator validator;
    private final GoodsSkuMapper goodsSkuMapper;
    private final CategoryMapper categoryMapper;
    private final StoreMapper storeMapper;
    private final PageDataMapper pageDataMapper;
    private final CouponActivityMapper couponActivityMapper;
    private final SkuPromotionQuerySupport promotionQueries;
    private final ArticleMapper articleMapper;

    // 与装修选择器的originalType对应，仅允许商城已有固定入口，不接收客户端提供的URL。
    private static final Set<String> OTHER_TARGETS = Set.of("home", "cart", "order", "user", "userInfo",
            "afterSale", "myCoupons", "collection", "msg", "merchantEntry", "coupon", "seckill", "group",
            "sign", "live", "kanjia", "point");

    /**
     * 读取当前配置；未配置时保留12件自动推荐，推广默认关闭。
     * @return 当前配置或兼容默认值
     */
    public PaymentSuccessSetting read() {
        Setting row = settingService.get(SettingEnum.PAYMENT_SUCCESS_SETTING.name());
        PaymentSuccessSetting config = row == null || CharSequenceUtil.isBlank(row.getSettingValue())
                ? new PaymentSuccessSetting() : JSONUtil.toBean(row.getSettingValue(), PaymentSuccessSetting.class);
        config.setStoreIds(storeIds(config));
        config.setStoreId(null);
        return config;
    }

    /**
     * 统一校验配置，不接受任意外链或客户端指定金额；已下架选品允许保留以便运营清理。
     * @param value 待保存配置JSON
     * @return 校验后的配置JSON
     * @throws ServiceException 字段、选品、分类店铺或推广目标非法
     */
    public String normalize(String value) {
        return normalize(value, true);
    }

    /**
     * 商品预览只校验配置结构，不以活动时间限制查看选品，也不保存设置。
     * @param value 待预览配置JSON
     * @return 校验后的配置JSON
     */
    public String normalizePreview(String value) {
        return normalize(value, false);
    }

    /**
     * 校验配置结构，并在保存时执行未来时间及已有活动保留规则。
     * @param value 配置JSON
     * @param saving 是否保存，商品预览不执行相对当前时间的校验
     * @return 规范化配置JSON
     */
    private String normalize(String value, boolean saving) {
        PaymentSuccessSetting config;
        try {
            config = JSONUtil.toBean(value, PaymentSuccessSetting.class);
        } catch (RuntimeException ex) {
            throw new ServiceException("支付成功页配置格式不正确");
        }
        if (config == null) throw new ServiceException("支付成功页配置不能为空");
        var errors = validator.validate(config);
        if (!errors.isEmpty()) throw new ServiceException(errors.iterator().next().getMessage());
        if (!Set.of(4, 6, 8, 12).contains(config.getGoodsLimit())) throw new ServiceException("商品展示数量仅支持4、6、8、12个");
        config.setSkuIds(new ArrayList<>(new LinkedHashSet<>(config.getSkuIds())));
        if (!config.getSkuIds().isEmpty() && goodsSkuMapper.selectBatchIds(config.getSkuIds()).size() != config.getSkuIds().size()) {
            throw new ServiceException("已选商品不存在，请重新选择");
        }
        if (Boolean.TRUE.equals(config.getGoodsEnabled()) && "MANUAL".equals(config.getGoodsSource()) && config.getSkuIds().isEmpty()) {
            throw new ServiceException("手动推荐至少选择一个商品");
        }
        if (CharSequenceUtil.isNotBlank(config.getCategoryId()) && categoryMapper.selectById(config.getCategoryId()) == null) {
            throw new ServiceException("选品分类不存在");
        }
        config.setStoreIds(storeIds(config));
        config.setStoreId(null);
        if (!config.getStoreIds().isEmpty() && storeMapper.selectBatchIds(config.getStoreIds()).size() != config.getStoreIds().size()) {
            throw new ServiceException("选品店铺不存在");
        }
        if (config.getStartTime() != null && config.getEndTime() != null && config.getEndTime() <= config.getStartTime()) {
            throw new ServiceException("推广结束时间必须晚于开始时间");
        }
        if (saving) validateSchedule(config);
        if (CharSequenceUtil.isNotBlank(config.getImage()) && !isImageUrl(config.getImage())) throw new ServiceException("推广图片仅支持HTTP或HTTPS地址");
        if (Boolean.TRUE.equals(config.getPromotionEnabled())) {
            if (CharSequenceUtil.isBlank(config.getImage())
                    || config.getStartTime() == null || config.getEndTime() == null) {
                throw new ServiceException("请完善推广图片和有效时间");
            }
            if (target(config, false) == null) throw new ServiceException("推广目标不存在、已下架或不支持移动端展示");
        }
        return JSONUtil.toJsonStr(config);
    }

    /**
     * 新设或调整的有效期必须晚于服务端当前毫秒时间。已开启且未结束的活动可保留原区间编辑内容，
     * 关闭活动可保留原区间；重新开启已关闭或已结束的活动需重新设置未来时间。
     * @param config 待保存配置
     */
    private void validateSchedule(PaymentSuccessSetting config) {
        long now = System.currentTimeMillis();
        if ((config.getStartTime() == null || config.getStartTime() > now)
                && (config.getEndTime() == null || config.getEndTime() > now)) return;
        PaymentSuccessSetting previous = read();
        boolean unchanged = Objects.equals(previous.getStartTime(), config.getStartTime())
                && Objects.equals(previous.getEndTime(), config.getEndTime());
        if (unchanged && (!Boolean.TRUE.equals(config.getPromotionEnabled())
                || (Boolean.TRUE.equals(previous.getPromotionEnabled())
                && config.getEndTime() != null && config.getEndTime() > now))) return;
        throw new ServiceException("推广有效时间必须晚于当前时间，请重新选择");
    }

    /**
     * 返回后台选品回显，保留已经下架或售罄的已选项，不改变运营排序。
     * @return 安全商品摘要，失效商品标注available=false
     */
    public List<PaymentSuccessGoodsVO> selectedGoods() {
        List<String> ids = read().getSkuIds();
        if (ids == null || ids.isEmpty()) return List.of();
        Map<String, GoodsSku> rows = new HashMap<>();
        goodsSkuMapper.selectBatchIds(ids).forEach(row -> rows.put(row.getId(), row));
        return ids.stream().map(id -> {
            if (rows.containsKey(id)) return summary(rows.get(id), false);
            PaymentSuccessGoodsVO missing = new PaymentSuccessGoodsVO();
            missing.setId(id); missing.setGoodsName("已删除商品（" + id + "）"); missing.setAvailable(false);
            return missing;
        }).toList();
    }

    /**
     * 按配置查询推荐。自动模式先选每个SPU的有效SKU再分页；手动模式按配置顺序去重且不自动补齐。
     * @param config 当前配置
     * @param excludedGoods 本次支付已购买的li_goods.id
     * @return 经过上架、审核、库存及SPU去重的买家安全摘要
     */
    public List<PaymentSuccessGoodsVO> recommend(PaymentSuccessSetting config, Set<String> excludedGoods) {
        if (!Boolean.TRUE.equals(config.getGoodsEnabled())) return List.of();
        QueryWrapper<GoodsSkuDTO> query = activeQuery();
        if (Boolean.TRUE.equals(config.getExcludePurchased()) && !excludedGoods.isEmpty()) query.notIn("gs.goods_id", excludedGoods);
        boolean manual = "MANUAL".equals(config.getGoodsSource());
        if (manual) {
            if (config.getSkuIds() == null || config.getSkuIds().isEmpty()) return List.of();
            query.in("gs.id", config.getSkuIds());
        } else {
            if (CharSequenceUtil.isNotBlank(config.getCategoryId())) query.apply("FIND_IN_SET({0}, gs.category_path) > 0", config.getCategoryId());
            List<String> stores = storeIds(config);
            if (!stores.isEmpty()) query.in("gs.store_id", stores);
            // 同一SPU只保留一个有效SKU；使用非关联子查询按goods_id聚合MIN(id)，避免li_goods_sku缺少goods_id索引时退化为O(N²)全表扫描超时。
            query.apply("gs.id IN (SELECT MIN(candidate.id) FROM li_goods_sku candidate WHERE candidate.market_enable = 'UPPER' "
                    + "AND candidate.auth_flag = 'PASS' AND candidate.delete_flag = 0 AND candidate.quantity > 0 GROUP BY candidate.goods_id)");
            if ("SALES".equals(config.getGoodsSort())) query.orderByDesc("IFNULL(gs.buy_count,0) + IFNULL(gs.virtual_sales,0)");
            else query.orderByDesc("g.create_time");
            query.orderByDesc("gs.id");
        }
        var page = goodsSkuMapper.queryByParams(new Page<>(1, manual ? 50 : config.getGoodsLimit(), false), query);
        List<GoodsSkuDTO> rows = new ArrayList<>(page.getRecords());
        if (manual) rows.sort(Comparator.comparingInt(row -> config.getSkuIds().indexOf(row.getId())));
        Set<String> seen = new HashSet<>();
        return rows.stream().filter(row -> seen.add(row.getGoodsId())).limit(config.getGoodsLimit()).map(row -> summary(row, true)).toList();
    }

    /**
     * 获取去重后的店铺范围；多选字段优先，显式空列表表示全部店铺，只有缺省时才回退旧单选字段。
     * @param config 当前或旧版配置
     * @return 按配置顺序去重的li_store.id列表，空列表表示不限店铺
     */
    private List<String> storeIds(PaymentSuccessSetting config) {
        if (config.getStoreIds() != null) return new ArrayList<>(new LinkedHashSet<>(config.getStoreIds()));
        return CharSequenceUtil.isNotBlank(config.getStoreId()) ? List.of(config.getStoreId()) : List.of();
    }

    /**
     * 解析装修公共选择器目标及旧配置，商品下架、店铺关闭、文章隐藏、专题关闭和券包失效均不返回入口。
     * @param config 推广配置
     * @param serving true为买家访问，需要核对券包当前有效期；false为保存预排期配置
     * @return 当前可用目标及展示字段，不可用时为空
     */
    public PaymentSuccessPromotionVO target(PaymentSuccessSetting config, boolean serving) {
        if (Set.of("GOODS", "SPECIAL", "COUPON_PACKAGE", "CATEGORY", "STORE", "ARTICLE", "OTHER").contains(config.getTargetType()) && CharSequenceUtil.isBlank(config.getTargetId())) return null;
        PaymentSuccessPromotionVO result = new PaymentSuccessPromotionVO();
        result.setImage(config.getImage());
        result.setTargetType(config.getTargetType()); result.setTargetId(config.getTargetId());
        switch (config.getTargetType()) {
            case "GOODS" -> {
                GoodsSku sku = goodsSkuMapper.selectById(config.getTargetId());
                if (sku == null || !Boolean.TRUE.equals(summary(sku, false).getAvailable())) return null;
                // 查询主商品删除状态，不能仅凭SKU的残留状态允许跳转。
                if (goodsSkuMapper.queryByParams(new Page<>(1, 1, false), activeQuery().eq("gs.id", sku.getId())).getRecords().isEmpty()) return null;
                result.setGoodsId(sku.getGoodsId());
            }
            case "SPECIAL" -> {
                PageData page = pageDataMapper.selectById(config.getTargetId());
                if (page == null || !"SPECIAL".equals(page.getPageType()) || !"OPEN".equals(page.getPageShow()) || "PC".equals(page.getPageClientType())) return null;
            }
            case "COUPON_PACKAGE" -> {
                CouponActivity activity = couponActivityMapper.selectById(config.getTargetId());
                if (activity == null || !"COUPON_PACKAGE".equals(activity.getCouponActivityType()) || activity.getStartTime() == null || activity.getEndTime() == null) return null;
                if (serving && (System.currentTimeMillis() < activity.getStartTime().getTime() || System.currentTimeMillis() >= activity.getEndTime().getTime())) return null;
            }
            case "CATEGORY" -> {
                var category = categoryMapper.selectById(config.getTargetId());
                if (category == null || Boolean.TRUE.equals(category.getDeleteFlag())) return null;
            }
            case "STORE" -> {
                var store = storeMapper.selectById(config.getTargetId());
                if (store == null || Boolean.TRUE.equals(store.getDeleteFlag()) || !"OPEN".equals(store.getStoreDisable())) return null;
            }
            case "ARTICLE" -> {
                var article = articleMapper.selectById(config.getTargetId());
                if (article == null || Boolean.TRUE.equals(article.getDeleteFlag()) || !Boolean.TRUE.equals(article.getOpenStatus())) return null;
                result.setTargetName(article.getTitle());
            }
            case "OTHER" -> { if (!OTHER_TARGETS.contains(config.getTargetId())) return null; }
            case "COUPON_CENTER", "SECKILL", "PINTUAN" -> result.setTargetId(null);
            default -> { return null; }
        }
        return result;
    }

    /**
     * 构建推荐和商品目标共用的有效SKU条件，主商品和SKU均未删除且有库存。
     * @return 不含客户端SQL片段的参数化查询
     */
    private QueryWrapper<GoodsSkuDTO> activeQuery() {
        return new QueryWrapper<GoodsSkuDTO>().eq("gs.market_enable", "UPPER").eq("gs.auth_flag", "PASS")
                .eq("gs.delete_flag", false).eq("g.delete_flag", false).gt("gs.quantity", 0)
                .apply("EXISTS (SELECT 1 FROM li_store st WHERE st.id = gs.store_id AND st.store_disable = 'OPEN' AND st.delete_flag = 0)");
    }

    /**
     * 将内部SKU转换为安全摘要；买家查询按现有单品促销能力补充活动价。
     * @param sku 内部SKU
     * @param withPromotion 是否补充买家促销价
     * @return 不包含成本、供应商或凭据的商品摘要
     */
    private PaymentSuccessGoodsVO summary(GoodsSku sku, boolean withPromotion) {
        PaymentSuccessGoodsVO vo = new PaymentSuccessGoodsVO();
        vo.setId(sku.getId()); vo.setGoodsId(sku.getGoodsId()); vo.setGoodsName(sku.getGoodsName()); vo.setThumbnail(sku.getThumbnail());
        vo.setPrice(sku.getPrice()); vo.setStoreName(sku.getStoreName()); vo.setSelfOperated(sku.getSelfOperated()); vo.setQuantity(sku.getQuantity());
        vo.setBuyCount((sku.getBuyCount() == null ? 0 : sku.getBuyCount()) + (sku.getVirtualSales() == null ? 0 : sku.getVirtualSales()));
        vo.setAvailable("UPPER".equals(sku.getMarketEnable()) && "PASS".equals(sku.getAuthFlag()) && !Boolean.TRUE.equals(sku.getDeleteFlag()) && sku.getQuantity() != null && sku.getQuantity() > 0);
        if (withPromotion) vo.setPromotionPrice(promotionQueries.getValidPromotionsGoodsPrice(sku.getId(),
                List.of(PromotionTypeEnum.SECKILL.name(), PromotionTypeEnum.PINTUAN.name(), PromotionTypeEnum.SINGLE_REDUCTION.name())));
        return vo;
    }

    /**
     * 限制图片为可展示的HTTP(S)地址，拒绝脚本、凭据或无主机地址。
     * @param value 图片地址
     * @return 地址是否符合协议白名单
     */
    private boolean isImageUrl(String value) {
        try {
            URI uri = URI.create(value);
            return uri.getScheme() != null && Set.of("http", "https").contains(uri.getScheme()) && uri.getHost() != null && uri.getUserInfo() == null;
        } catch (IllegalArgumentException ex) { return false; }
    }
}
