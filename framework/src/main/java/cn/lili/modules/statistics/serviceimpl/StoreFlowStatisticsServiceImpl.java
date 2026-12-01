package cn.lili.modules.statistics.serviceimpl;

import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.utils.StringUtils;
import cn.lili.modules.goods.entity.dos.Category;
import cn.lili.modules.goods.service.CategoryService;
import cn.lili.modules.order.order.entity.dos.StoreFlow;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.enums.FlowTypeEnum;
import cn.lili.modules.statistics.entity.dto.GoodsStatisticsQueryParam;
import cn.lili.modules.statistics.entity.dto.StatisticsQueryParam;
import cn.lili.modules.statistics.entity.enums.StatisticsQuery;
import cn.lili.modules.statistics.entity.vo.CategoryStatisticsDataVO;
import cn.lili.modules.statistics.entity.vo.GoodsStatisticsDataVO;
import cn.lili.modules.statistics.entity.vo.OrderOverviewVO;
import cn.lili.modules.statistics.entity.vo.StoreStatisticsDataVO;
import cn.lili.modules.statistics.mapper.StoreFlowStatisticsMapper;
import cn.lili.modules.statistics.mapper.OrderStatisticsMapper;
import cn.lili.modules.statistics.service.StoreFlowStatisticsService;
import cn.lili.modules.statistics.util.StatisticsDateUtil;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.baomidou.mybatisplus.extension.toolkit.SqlHelper;
import lombok.RequiredArgsConstructor;
import org.apache.ibatis.logging.LogFactory;
import org.springframework.stereotype.Service;

import java.math.BigDecimal;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;

/**
 * 店铺流水统计业务层实现
 * 订单聚合直接使用统计存储，不回调汇总本组件结果的订单统计服务。
 *
 * @author Bulbasaur
 * @since 2020/12/9 11:30
 */
@Service
@RequiredArgsConstructor
public class StoreFlowStatisticsServiceImpl implements StoreFlowStatisticsService {

    /** 店铺流水统计数据访问层 */
    private final StoreFlowStatisticsMapper storeFlowStatisticsMapper;
    /** 订单统计数据访问层 */
    private final OrderStatisticsMapper orderStatisticsMapper;
    /** 商品分类服务 */
    private final CategoryService categoryService;

    @Override
    public List<GoodsStatisticsDataVO> getGoodsStatisticsData(GoodsStatisticsQueryParam goodsStatisticsQueryParam, Integer num) {
        //获取查询条件
        QueryWrapper queryWrapper = getQueryWrapper(goodsStatisticsQueryParam);
        //根据商品分组
        queryWrapper.groupBy("goods_id");
        queryWrapper.groupBy("goods_name");

        queryWrapper.eq(!StringUtils.isEmpty(goodsStatisticsQueryParam.getStoreId()), "store_id", goodsStatisticsQueryParam.getStoreId());
        //查询前X记录
        Page page = new Page<GoodsStatisticsDataVO>(1, num);
        return storeFlowStatisticsMapper.getGoodsStatisticsData(page, queryWrapper);
    }

    @Override
    public List<CategoryStatisticsDataVO> getCategoryStatisticsData(GoodsStatisticsQueryParam goodsStatisticsQueryParam) {
        //获取查询条件
        QueryWrapper queryWrapper = getQueryWrapper(goodsStatisticsQueryParam);
        //根据分类分组
        queryWrapper.groupBy("category_id");
        queryWrapper.eq(StringUtils.isNotEmpty(goodsStatisticsQueryParam.getStoreId()), "store_id", goodsStatisticsQueryParam.getStoreId());
        List<CategoryStatisticsDataVO> list = storeFlowStatisticsMapper.getCateGoryStatisticsData(queryWrapper);
        fillCategoryName(list);
        return list;
    }

    @Override
    public List<StoreStatisticsDataVO> getStoreStatisticsData(Page page, QueryWrapper queryWrapper) {
        queryWrapper.apply("COALESCE(order_promotion_type, '') <> {0}", "LOTTERY");
        return storeFlowStatisticsMapper.getStoreStatisticsData(page, queryWrapper);
    }

    @Override
    public Map<String, Object> getOrderStatisticsPrice() {
        QueryWrapper queryWrapper = Wrappers.query();
        // 奖品履约不属于用户购买，不计销售件数、订单数或付款人数。
        queryWrapper.apply("COALESCE(order_promotion_type, '') <> {0}", "LOTTERY");
        //支付订单
        queryWrapper.eq("flow_type", FlowTypeEnum.PAY.name());

        //商家查询，则增加商家判定
        AuthUser authUser = UserContext.getCurrentUser();
        if (authUser.getRole().equals(UserEnums.STORE)) {
            queryWrapper.eq("store_id", authUser.getStoreId());
        }
        //大于今天凌晨
        queryWrapper.ge("create_time", cn.lili.common.utils.DateUtil.startOfTodDayTime());

        queryWrapper.select("SUM(final_price) AS price , COUNT(0) AS num");
        return getFlowMap(queryWrapper);
    }


    @Override
    public void overview(Date[] dates, OrderOverviewVO orderOverviewVO, StatisticsQueryParam statisticsQueryParam) {
        //下单统计
        initOrder(dates, orderOverviewVO, statisticsQueryParam);

        //付款统计
        initPayment(dates, orderOverviewVO, statisticsQueryParam);

        //退单统计
        initAfterSale(dates, orderOverviewVO, statisticsQueryParam);
    }

    /**
     * 批量回填分类统计结果中的分类名称（缺失时兜底使用分类 ID）
     *
     * @param list 分类统计数据列表
     */
    private void fillCategoryName(List<CategoryStatisticsDataVO> list) {
        if (list == null || list.isEmpty()) {
            return;
        }
        List<String> ids = list.stream()
                .map(CategoryStatisticsDataVO::getCategoryId)
                .filter(Objects::nonNull)
                .distinct()
                .collect(Collectors.toList());
        if (ids.isEmpty()) {
            return;
        }
        Map<String, String> nameMap = new HashMap<>();
        List<Category> categories = categoryService.listByIds(ids);
        if (categories != null) {
            for (Category category : categories) {
                nameMap.put(String.valueOf(category.getId()), category.getName());
            }
        }
        for (CategoryStatisticsDataVO vo : list) {
            if (vo.getCategoryId() == null) {
                continue;
            }
            vo.setCategoryName(nameMap.getOrDefault(vo.getCategoryId(), vo.getCategoryId()));
        }
    }

    /**
     * 订单统计-下单属性填充
     *
     * @param dates                统计起止时间数组
     * @param orderOverviewVO      订单概况视图
     * @param statisticsQueryParam 统计查询参数
     */
    private void initOrder(Date[] dates, OrderOverviewVO orderOverviewVO, StatisticsQueryParam statisticsQueryParam) {
        //构建查询条件
        QueryWrapper queryWrapper = Wrappers.query();
        //时间区间
        queryWrapper.between("create_time", dates[0], dates[1]);
        //如果有店铺id传入，则查询店铺
        if (StringUtils.isNotEmpty(statisticsQueryParam.getStoreId())) {
            queryWrapper.eq("store_id", statisticsQueryParam.getStoreId());
        }
        queryWrapper.apply("COALESCE(order_promotion_type, '') <> {0}", "LOTTERY");
        //查询流水金额和订单数量
        queryWrapper.select("SUM(flow_price) AS price , COUNT(0) AS num");
        //获取查询结果
        Map<String, Object> order = getOrderMap(queryWrapper);
        //赋予订单数和流水金额
        orderOverviewVO.setOrderNum(order != null && order.containsKey("num") ? Long.parseLong(order.get("num").toString()) : 0L);
        orderOverviewVO.setOrderAmount(order != null && order.get("price") != null ? new BigDecimal(order.get("price").toString()) : BigDecimal.ZERO);

        //查询下单人数
        queryWrapper = Wrappers.query();
        //时间区间
        queryWrapper.between("create_time", dates[0], dates[1]);
        //如果有店铺id传入，则查询店铺
        if (StringUtils.isNotEmpty(statisticsQueryParam.getStoreId())) {
            queryWrapper.eq("store_id", statisticsQueryParam.getStoreId());
        }
        queryWrapper.apply("COALESCE(order_promotion_type, '') <> {0}", "LOTTERY");
        //查询下单人数的sql
        queryWrapper.select("count(DISTINCT member_id) AS num");
        //获取查询结果
        Map memberNum = getOrderMap(queryWrapper);
        //写入下单人数
        orderOverviewVO.setOrderMemberNum(memberNum != null && memberNum.containsKey("num") ? Long.parseLong(memberNum.get("num").toString()) : 0L);
    }

    /**
     * 执行原有订单聚合条件，沿用服务getMap的取首条结果及空结果返回null的规则。
     *
     * @param queryWrapper 原有时间范围、店铺范围和聚合字段条件
     * @return 首条聚合结果，无记录时为null
     */
    private Map<String, Object> getOrderMap(QueryWrapper<Order> queryWrapper) {
        return SqlHelper.getObject(LogFactory.getLog(StoreFlowStatisticsServiceImpl.class),
                orderStatisticsMapper.selectMaps(queryWrapper));
    }

    /**
     * 执行店铺流水聚合查询并取首条结果
     *
     * @param queryWrapper 查询包装器
     * @return 首条聚合结果，无记录时为 null
     */
    private Map<String, Object> getFlowMap(QueryWrapper<StoreFlow> queryWrapper) {
        return SqlHelper.getObject(LogFactory.getLog(StoreFlowStatisticsServiceImpl.class),
                storeFlowStatisticsMapper.selectMaps(queryWrapper));
    }

    /**
     * 订单统计-付款属性填充
     *
     * @param dates                统计起止时间数组
     * @param orderOverviewVO      订单概况视图
     * @param statisticsQueryParam 统计查询参数
     */
    private void initPayment(Date[] dates, OrderOverviewVO orderOverviewVO, StatisticsQueryParam statisticsQueryParam) {
        //付款订单数，付款金额
        QueryWrapper queryWrapper = Wrappers.query();
        // 奖品履约不属于用户购买，不计销售件数、订单数或付款人数。
        queryWrapper.apply("COALESCE(order_promotion_type, '') <> {0}", "LOTTERY");
        queryWrapper.between("create_time", dates[0], dates[1]);
        //如果有店铺id传入，则查询店铺
        if (StringUtils.isNotEmpty(statisticsQueryParam.getStoreId())) {
            queryWrapper.eq("store_id", statisticsQueryParam.getStoreId());
        }
        queryWrapper.select("SUM(final_price) AS price , COUNT(0) AS num");
        queryWrapper.eq("flow_type", FlowTypeEnum.PAY.name());
        Map payment = getFlowMap(queryWrapper);

        orderOverviewVO.setPaymentOrderNum(payment != null && payment.containsKey("num") ? Long.parseLong(payment.get("num").toString()) : 0L);
        orderOverviewVO.setPaymentAmount(payment != null && payment.get("price") != null ? new BigDecimal(payment.get("price").toString()) : BigDecimal.ZERO);

        //如果有店铺id传入，则查询店铺
        if (StringUtils.isNotEmpty(statisticsQueryParam.getStoreId())) {
            orderOverviewVO.setPaymentsNum(storeFlowStatisticsMapper.countPayersByStore(statisticsQueryParam.getStoreId(), dates[0], dates[1]));
        } else {
            orderOverviewVO.setPaymentsNum(storeFlowStatisticsMapper.countPayers(dates[0], dates[1]));
        }
    }

    /**
     * 订单统计-退款属性填充
     *
     * @param dates                统计起止时间数组
     * @param orderOverviewVO      订单概况视图
     * @param statisticsQueryParam 统计查询参数
     */
    private void initAfterSale(Date[] dates, OrderOverviewVO orderOverviewVO, StatisticsQueryParam statisticsQueryParam) {
        //付款订单数，付款金额
        QueryWrapper queryWrapper = Wrappers.query();
        // 奖品履约不属于用户购买，不计销售件数、订单数或付款人数。
        queryWrapper.apply("COALESCE(order_promotion_type, '') <> {0}", "LOTTERY");
        queryWrapper.between("create_time", dates[0], dates[1]);
        queryWrapper.select("SUM(final_price) AS price , COUNT(0) AS num");
        //如果有店铺id传入，则查询店铺
        if (StringUtils.isNotEmpty(statisticsQueryParam.getStoreId())) {
            queryWrapper.eq("store_id", statisticsQueryParam.getStoreId());
        }
        queryWrapper.eq("flow_type", FlowTypeEnum.REFUND.name());
        Map payment = getFlowMap(queryWrapper);

        orderOverviewVO.setRefundOrderNum(payment != null && payment.containsKey("num") ? Long.parseLong(payment.get("num").toString()) : 0L);
        orderOverviewVO.setRefundOrderPrice(payment != null && payment.get("price") != null ? new BigDecimal(payment.get("price").toString()) : BigDecimal.ZERO);
    }


    /**
     * 按商品统计查询参数组织付款流水查询条件（排除抽奖履约单）
     *
     * @param goodsStatisticsQueryParam 商品统计查询参数
     * @return 付款流水查询包装器
     */
    private QueryWrapper getQueryWrapper(GoodsStatisticsQueryParam goodsStatisticsQueryParam) {

        QueryWrapper queryWrapper = Wrappers.query();
        // 奖品履约不属于用户购买，不计销售件数、订单数或付款人数。
        queryWrapper.apply("COALESCE(order_promotion_type, '') <> {0}", "LOTTERY");
        //判断搜索类型是：年、月
        Date[] date = StatisticsDateUtil.getDateArray(goodsStatisticsQueryParam);
        queryWrapper.between("create_time", date[0], date[1]);

        //判断是按照数量统计还是按照金额统计
        if (StatisticsQuery.PRICE.name().equals(goodsStatisticsQueryParam.getType())) {
            queryWrapper.orderByDesc("price");
        } else {
            queryWrapper.orderByDesc("orderNum");
        }
        //设置为付款查询
        queryWrapper.eq("flow_type", FlowTypeEnum.PAY.name());
        return queryWrapper;
    }

}
