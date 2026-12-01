package cn.lili.modules.goods.service;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.entity.dos.Goods;
import cn.lili.modules.goods.entity.dos.GoodsArrivalEvent;
import cn.lili.modules.goods.entity.dos.GoodsArrivalRegistration;
import cn.lili.modules.goods.entity.dos.GoodsArrivalRestock;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.vos.GoodsArrivalStateVO;
import cn.lili.modules.goods.mapper.GoodsArrivalEventMapper;
import cn.lili.modules.goods.mapper.GoodsArrivalRegistrationMapper;
import cn.lili.modules.goods.mapper.GoodsArrivalRestockMapper;
import cn.lili.modules.goods.mapper.GoodsMapper;
import cn.lili.modules.goods.support.GoodsArrivalSignal;
import cn.lili.modules.message.entity.dos.MemberMessage;
import cn.lili.modules.message.entity.dos.NoticeMessage;
import cn.lili.modules.message.entity.enums.NoticeMessageNodeEnum;
import cn.lili.modules.message.service.MemberMessageService;
import cn.lili.modules.message.service.NoticeMessageService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import lombok.extern.slf4j.Slf4j;
import org.springframework.context.event.EventListener;
import org.springframework.stereotype.Service;
import org.springframework.transaction.PlatformTransactionManager;
import org.springframework.transaction.annotation.Propagation;
import org.springframework.transaction.annotation.Transactional;
import org.springframework.transaction.support.TransactionTemplate;

import java.time.Duration;
import java.time.ZoneId;
import java.time.format.DateTimeFormatter;
import java.util.Date;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;

/**
 * 缺货登记及持久通知任务：主动补货同事务记录事件，每分钟分批展开并重试。
 * SKU行锁消除登记与补货竞态，登记行锁及原子提交保证站内信幂等；仅发送站内信，有效期为补货起24小时。
 *
 * @author Bulbasaur
 * @since 2026-11-22
 */
@Slf4j
@Service
public class GoodsArrivalNoticeService {

    public static final String SCENE = "GOODS_ARRIVAL";

    /** 事件展开与通知发送使用的短事务模板 */
    private final TransactionTemplate transactions;

    /** 缺货登记数据访问 */
    private final GoodsArrivalRegistrationMapper registrations;

    /** 到货补货事件数据访问 */
    private final GoodsArrivalEventMapper events;

    /** 补货幂等记录数据访问 */
    private final GoodsArrivalRestockMapper restocks;

    /** 商品数据访问 */
    private final GoodsMapper goodsMapper;

    /** 商品SKU服务 */
    private final GoodsSkuService skuService;

    /** 会员站内信服务 */
    private final MemberMessageService memberMessages;

    /** 站内信模板服务 */
    private final NoticeMessageService noticeTemplates;

    /**
     * 初始化到货提醒服务及短事务执行器，事件展开与站内信发送分别提交。
     *
     * @param manager         事务管理器
     * @param registrations   缺货登记数据访问
     * @param events          到货补货事件数据访问
     * @param restocks        补货幂等记录数据访问
     * @param goodsMapper     商品数据访问
     * @param skuService      商品SKU服务
     * @param memberMessages  会员站内信服务
     * @param noticeTemplates 站内信模板服务
     */
    public GoodsArrivalNoticeService(
            PlatformTransactionManager manager,
            GoodsArrivalRegistrationMapper registrations,
            GoodsArrivalEventMapper events,
            GoodsArrivalRestockMapper restocks,
            GoodsMapper goodsMapper,
            GoodsSkuService skuService,
            MemberMessageService memberMessages,
            NoticeMessageService noticeTemplates) {
        this.transactions = new TransactionTemplate(manager);
        this.registrations = registrations;
        this.events = events;
        this.restocks = restocks;
        this.goodsMapper = goodsMapper;
        this.skuService = skuService;
        this.memberMessages = memberMessages;
        this.noticeTemplates = noticeTemplates;
    }

    /**
     * 后台主动补货入口，复用普通SKU库存服务的数量校验、缓存及商品总库存同步。
     *
     * @param skuId     SKU ID
     * @param quantity  增加的正整数库存
     * @param operator  服务端当前操作人
     * @param requestId 网络重试复用的请求ID
     */
    @Transactional(rollbackFor = Exception.class)
    public void restock(String skuId, Integer quantity, String operator, String requestId) {
        if (quantity == null || quantity <= 0 || requestId == null || requestId.isBlank() || requestId.length() > 64) {
            throw new ServiceException("补货数量须为正整数，且必须提供有效请求ID");
        }
        GoodsSku sku = registrations.lockSku(skuId);
        if (sku == null || Boolean.TRUE.equals(sku.getDeleteFlag()) || !normalStockType(sku.getGoodsType())) {
            throw new ServiceException("主动补货入口仅支持采用普通SKU库存的商品");
        }
        GoodsArrivalRestock prior = restocks.selectById(requestId);
        if (prior != null) {
            if (!skuId.equals(prior.getSkuId()) || !quantity.equals(prior.getQuantity()) || !Objects.equals(operator, prior.getOperator())) {
                throw new ServiceException("补货请求ID不可用于不同操作");
            }
            return;
        }
        GoodsArrivalRestock operation = new GoodsArrivalRestock();
        operation.setId(requestId);
        operation.setSkuId(skuId);
        operation.setQuantity(quantity);
        operation.setOperator(operator);
        restocks.insert(operation);
        var context = cn.lili.modules.stock.entity.dto.StockFlowContext.of(
                cn.lili.modules.stock.entity.enums.StockFlowTypeEnum.MANUAL_ADJUST,
                requestId, operator, "后台修改商品库存");
        context.setArrivalReminder(true);
        var stock = new cn.lili.modules.goods.entity.dto.GoodsSkuStockDTO();
        stock.setSkuId(skuId);
        stock.setGoodsId(sku.getGoodsId());
        stock.setQuantity(quantity);
        stock.setType("ADD");
        skuService.updateStocksByType(List.of(stock), context);
    }

    /**
     * 查询本人的有效登记。
     *
     * @param memberId 当前会员
     * @param skuId    规格
     * @return 登记状态
     */
    public GoodsArrivalStateVO state(String memberId, String skuId) {
        return new GoodsArrivalStateVO(active(memberId, skuId) != null);
    }

    /**
     * 锁定SKU后登记，仅提供站内信提醒，重复请求不创建新轮次或商户消息。
     * 新登记与所属店铺站内信同事务提交，消息写入失败一起回滚，客户端重试不会漏发或重复发送。
     *
     * @param memberId 当前会员
     * @param skuId    规格
     * @return 登记状态
     */
    @Transactional(rollbackFor = Exception.class)
    public GoodsArrivalStateVO register(String memberId, String skuId) {
        GoodsSku sku = registrations.lockSku(skuId);
        if (!available(sku)) {
            throw new ServiceException("商品不可登记到货提醒");
        }
        if (active(memberId, skuId) != null) {
            return new GoodsArrivalStateVO(true);
        }
        if (skuService.getStock(skuId) > 0) {
            throw new ServiceException("商品已有库存，可直接购买");
        }
        GoodsArrivalRegistration row = new GoodsArrivalRegistration();
        row.setId(UUID.randomUUID().toString().replace("-", ""));
        row.setMemberId(memberId);
        row.setGoodsId(sku.getGoodsId());
        row.setSkuId(skuId);
        row.setStatus("WAITING");
        row.setActiveSlot(1);
        row.setNoticeStatus("PENDING");
        row.setNoticeAttempts(0);
        registrations.insert(row);
        noticeTemplates.storeNotice("arrival-store-" + row.getId(), sku.getStoreId(), sku.getStoreName(),
                NoticeMessageNodeEnum.STORE_GOODS_ARRIVAL_REGISTERED,
                Map.of("goods_name", Objects.toString(sku.getGoodsName(), ""),
                        "goods_specs", Objects.toString(sku.getSimpleSpecs(), "默认规格"), "sku_id", skuId));
        return new GoodsArrivalStateVO(true);
    }

    /**
     * 幂等取消本人的有效轮次，等待登记锁以免与站内信写入交错。
     *
     * @param memberId 当前会员
     * @param skuId    规格
     */
    @Transactional(rollbackFor = Exception.class)
    public void cancel(String memberId, String skuId) {
        GoodsArrivalRegistration active = active(memberId, skuId);
        if (active == null) {
            return;
        }
        GoodsArrivalRegistration row = registrations.lockRegistration(active.getId());
        if (row.getActiveSlot() == null) {
            return;
        }
        row.setStatus("CANCELLED");
        row.setActiveSlot(null);
        registrations.updateById(row);
    }

    /**
     * 同步监听，强制加入库存事务；事件插入失败必须令补货回滚，防止已补货却丢失触发依据。
     *
     * @param signal 可信主动库存入口发布的信号
     */
    @EventListener
    @Transactional(propagation = Propagation.MANDATORY)
    public void recordRestock(GoodsArrivalSignal signal) {
        GoodsArrivalEvent event = new GoodsArrivalEvent();
        event.setSkuId(signal.getSkuId());
        event.setRegistrationCutoff(Objects.requireNonNullElse(registrations.registrationCutoff(signal.getSkuId()), 0L));
        event.setOccurredAt(new Date(signal.getTimestamp()));
        event.setProcessed(false);
        events.insert(event);
    }

    /**
     * 每分钟有界批处理，事件、会员逐个失败隔离，多节点重复执行由数据库行锁防重。
     */
    @Transactional(propagation = Propagation.NOT_SUPPORTED)
    public void execute() {
        for (GoodsArrivalEvent event : events.selectList(new LambdaQueryWrapper<GoodsArrivalEvent>()
                .eq(GoodsArrivalEvent::getProcessed, false).orderByAsc(GoodsArrivalEvent::getOccurredAt).last("LIMIT 20"))) {
            try {
                transactions.executeWithoutResult(tx -> expand(event.getId()));
            } catch (Exception e) {
                log.error("到货事件展开失败 eventId={}", event.getId(), e);
            }
        }
        for (GoodsArrivalRegistration row : registrations.selectDue(new Date())) {
            try {
                process(row.getId());
            } catch (Exception e) {
                log.error("到货任务处理失败 registrationId={}", row.getId(), e);
            }
        }
    }

    /**
     * 计算1、5、30分钟退避时间。
     *
     * @param now      失败时刻
     * @param attempts 已尝试次数
     * @return 下次时间
     */
    public static Date nextAttempt(Date now, int attempts) {
        long minutes = attempts <= 1 ? 1 : attempts == 2 ? 5 : 30;
        return new Date(now.getTime() + Duration.ofMinutes(minutes).toMillis());
    }

    /**
     * 每个事件最多激活100名会员；按补货时登记序号快照限定范围，不依赖跨节点时间比较。
     *
     * @param eventId 持久事件ID
     */
    private void expand(String eventId) {
        GoodsArrivalEvent event = events.selectOne(new LambdaQueryWrapper<GoodsArrivalEvent>()
                .eq(GoodsArrivalEvent::getId, eventId).last("FOR UPDATE"));
        if (event == null || Boolean.TRUE.equals(event.getProcessed())) {
            return;
        }
        Date now = new Date();
        Date expires = new Date(event.getOccurredAt().getTime() + Duration.ofHours(24).toMillis());
        if (!now.before(expires)) {
            event.setProcessed(true);
            events.updateById(event);
            return;
        }
        List<GoodsArrivalRegistration> waiting = registrations.selectList(new LambdaQueryWrapper<GoodsArrivalRegistration>()
                .eq(GoodsArrivalRegistration::getSkuId, event.getSkuId())
                .in(GoodsArrivalRegistration::getStatus, "WAITING", "PROCESSING")
                .le(GoodsArrivalRegistration::getRegistrationSequence, event.getRegistrationCutoff())
                .and(w -> w.isNull(GoodsArrivalRegistration::getEventId).or().ne(GoodsArrivalRegistration::getEventId, eventId))
                .and(w -> w.isNull(GoodsArrivalRegistration::getExpiresAt).or().lt(GoodsArrivalRegistration::getExpiresAt, expires))
                .orderByAsc(GoodsArrivalRegistration::getId).last("LIMIT 100 FOR UPDATE"));
        for (GoodsArrivalRegistration row : waiting) {
            row.setStatus("PROCESSING");
            row.setEventId(eventId);
            row.setExpiresAt(expires);
            row.setNoticeStatus("PENDING");
            row.setNoticeAttempts(0);
            row.setNoticeNextAt(now);
            registrations.updateById(row);
        }
        if (waiting.size() < 100) {
            event.setProcessed(true);
            events.updateById(event);
        }
    }

    /**
     * 站内信在短事务内保存，失败后单独记录重试计划，不回滚已完成的补货。
     *
     * @param id 一轮登记ID
     */
    private void process(String id) {
        try {
            transactions.executeWithoutResult(tx -> sendNotice(id));
        } catch (Exception e) {
            transactions.executeWithoutResult(tx -> {
                GoodsArrivalRegistration row = registrations.lockRegistration(id);
                if (row != null && "PROCESSING".equals(row.getStatus()) && retryable(row.getNoticeStatus())) {
                    failNotice(row, e.getMessage());
                    registrations.updateById(row);
                }
            });
        }
    }

    /**
     * 站内信及成功状态在登记行锁下同事务保存，重复调度不重复写消息。
     *
     * @param id 登记ID
     */
    private void sendNotice(String id) {
        GoodsArrivalRegistration row = registrations.lockRegistration(id);
        if (!eligible(row)) {
            return;
        }
        if (!"PROCESSING".equals(row.getStatus()) || !retryable(row.getNoticeStatus()) || !due(row.getNoticeNextAt())) {
            return;
        }
        GoodsSku sku = skuService.getById(row.getSkuId());
        if (!checkSale(row, sku)) {
            return;
        }
        NoticeMessage template = noticeTemplates.getOne(new LambdaQueryWrapper<NoticeMessage>()
                .eq(NoticeMessage::getSceneCode, SCENE).eq(NoticeMessage::getType, "MEMBER").last("LIMIT 1"), false);
        if (template == null || !"OPEN".equals(template.getNoticeStatus())) {
            row.setNoticeStatus("FAILED");
            row.setNoticeError("到货提醒站内信模板未配置或关闭");
            registrations.updateById(row);
            return;
        }
        String content = template.getNoticeContent();
        for (Map.Entry<String, String> entry : parameters(sku).entrySet()) {
            content = content.replace("#{" + entry.getKey() + "}", entry.getValue())
                    .replace("{" + entry.getKey() + "}", entry.getValue());
        }
        MemberMessage message = new MemberMessage();
        // 兼容既有BIGINT消息主键；登记行锁及消息/成功状态同事务提交负责防重，不依赖字符串主键。
        message.setId(com.baomidou.mybatisplus.core.toolkit.IdWorker.getIdStr());
        message.setMemberId(row.getMemberId());
        message.setTitle(template.getNoticeTitle());
        message.setContent(content);
        message.setBusinessType(SCENE);
        message.setBusinessId(row.getSkuId());
        message.setMessageId(row.getGoodsId());
        if (!memberMessages.save(message)) {
            throw new IllegalStateException("站内信保存失败");
        }
        row.setNoticeStatus("SUCCESS");
        row.setNoticeAttempts(row.getNoticeAttempts() + 1);
        row.setStatus("NOTIFIED");
        row.setActiveSlot(null);
        registrations.updateById(row);
    }

    /**
     * 校验任务期限并收尾，站内信未成功的轮次回到等待，只等待新的主动补货事件。
     *
     * @param row 锁定登记
     * @return 是否仍在可处理状态和有效期内
     */
    private boolean eligible(GoodsArrivalRegistration row) {
        if (row == null || !"PROCESSING".equals(row.getStatus())) {
            return false;
        }
        if (row.getExpiresAt() != null && !new Date().before(row.getExpiresAt())) {
            if (!"SUCCESS".equals(row.getNoticeStatus())) {
                row.setStatus("WAITING");
                row.setNoticeStatus("EXPIRED");
            }
            registrations.updateById(row);
            return false;
        }
        return true;
    }

    /**
     * 发送前复核商品和缓存可售库存；未发送时售罄退回等待下一次主动补货。
     *
     * @param row 锁定登记
     * @param sku 当前规格
     * @return 可发送
     */
    private boolean checkSale(GoodsArrivalRegistration row, GoodsSku sku) {
        if (!available(sku)) {
            row.setStatus("INVALID");
            row.setActiveSlot(null);
            registrations.updateById(row);
            return false;
        }
        if (skuService.getStock(row.getSkuId()) <= 0) {
            if (!"SUCCESS".equals(row.getNoticeStatus())) {
                row.setStatus("WAITING");
                row.setNoticeStatus("EXPIRED");
            }
            registrations.updateById(row);
            return false;
        }
        return true;
    }

    /**
     * 校验SPU与SKU当前上架及审核状态，首版支持使用普通SKU库存的实物和虚拟商品。
     *
     * @param sku 当前SKU
     * @return 是否可登记/提醒
     */
    private boolean available(GoodsSku sku) {
        if (sku == null || Boolean.TRUE.equals(sku.getDeleteFlag()) || !normalStockType(sku.getGoodsType())
                || !"UPPER".equals(sku.getMarketEnable()) || !"PASS".equals(sku.getAuthFlag())) {
            return false;
        }
        Goods goods = goodsMapper.selectById(sku.getGoodsId());
        return goods != null && !Boolean.TRUE.equals(goods.getDeleteFlag())
                && "UPPER".equals(goods.getMarketEnable()) && "PASS".equals(goods.getAuthFlag());
    }

    /**
     * 查找本人唯一有效登记。
     *
     * @param memberId 会员
     * @param skuId    规格
     * @return 登记或空
     */
    private GoodsArrivalRegistration active(String memberId, String skuId) {
        return registrations.selectOne(new LambdaQueryWrapper<GoodsArrivalRegistration>()
                .eq(GoodsArrivalRegistration::getMemberId, memberId).eq(GoodsArrivalRegistration::getSkuId, skuId)
                .eq(GoodsArrivalRegistration::getActiveSlot, 1));
    }

    /**
     * 排除卡密池和预约时段库存，其到货规则与普通SKU库存不同。
     *
     * @param type 商品类型
     * @return 是否使用本期普通SKU库存规则
     */
    private boolean normalStockType(String type) {
        return "PHYSICAL_GOODS".equals(type) || "VIRTUAL_GOODS".equals(type);
    }

    /**
     * 生成通知变量，不含内部价格。
     *
     * @param sku 当前SKU
     * @return 模板参数
     */
    private Map<String, String> parameters(GoodsSku sku) {
        return Map.of("goods_name", sku == null ? "商品" : Objects.toString(sku.getGoodsName(), "商品"),
                "goods_specs", sku == null ? "" : Objects.toString(sku.getSimpleSpecs(), ""),
                "stock_time", DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss").withZone(ZoneId.of("Asia/Shanghai")).format(java.time.Instant.now()));
    }

    /**
     * 保存明确失败的重试次数，上限为首次加三次重试。
     *
     * @param row   锁定登记
     * @param error 失败原因
     */
    private void failNotice(GoodsArrivalRegistration row, String error) {
        row.setNoticeAttempts(row.getNoticeAttempts() + 1);
        row.setNoticeStatus(row.getNoticeAttempts() >= 4 ? "FAILED" : "RETRY");
        row.setNoticeNextAt(nextAttempt(new Date(), row.getNoticeAttempts()));
        row.setNoticeError(shortError(error));
    }

    /**
     * 判断是否可自动发送。
     *
     * @param status 渠道状态
     * @return 仅待发送或明确可重试
     */
    private boolean retryable(String status) {
        return "PENDING".equals(status) || "RETRY".equals(status);
    }

    /**
     * 判断是否到执行时间。
     *
     * @param at 下次时间
     * @return 已到期
     */
    private boolean due(Date at) {
        return at == null || !new Date().before(at);
    }

    /**
     * 限制失败原因长度。
     *
     * @param error 错误
     * @return 最多500字符
     */
    private String shortError(String error) {
        String value = Objects.toString(error, "未知错误");
        return value.substring(0, Math.min(500, value.length()));
    }

}
