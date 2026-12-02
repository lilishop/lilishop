package cn.lili.modules.member.serviceimpl;

import cn.hutool.core.date.DateTime;
import cn.hutool.core.date.DateUtil;
import cn.hutool.core.text.CharSequenceUtil;
import cn.hutool.json.JSONUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.enums.SwitchEnum;
import cn.lili.common.event.TransactionCommitSendMQEvent;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.sensitive.SensitiveFilterScene;
import cn.lili.common.sensitive.SensitiveWordsHelper;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.entity.dos.MemberEvaluation;
import cn.lili.modules.member.entity.dto.EvaluationQueryParams;
import cn.lili.modules.member.entity.dto.MemberEvaluationDTO;
import cn.lili.modules.member.entity.enums.EvaluationGradeEnum;
import cn.lili.modules.member.entity.vo.EvaluationNumberVO;
import cn.lili.modules.member.entity.vo.MemberEvaluationListVO;
import cn.lili.modules.member.entity.vo.MemberEvaluationVO;
import cn.lili.modules.member.entity.vo.StoreRatingVO;
import cn.lili.modules.member.mapper.MemberEvaluationMapper;
import cn.lili.modules.member.service.MemberEvaluationService;
import cn.lili.modules.member.service.MemberService;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.enums.CommentStatusEnum;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.mybatis.util.PageUtil;
import cn.lili.rocketmq.tags.GoodsTagsEnum;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.conditions.update.UpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.List;
import java.util.Map;

/**
 * 客户商品评价业务层实现
 * 评价所需订单通过存储层读取，不依赖包含评价相关协作的完整订单服务。
 *
 * @author Bulbasaur
 * @since 2020-02-25 14:10:16
 */
@Service
@RequiredArgsConstructor
public class MemberEvaluationServiceImpl implements MemberEvaluationService {

    /** 客户商品评价数据访问层 */
    private final MemberEvaluationMapper memberEvaluationMapper;

    /** 订单数据访问层 */
    private final OrderMapper orderMapper;

    /** 子订单服务 */
    private final OrderItemService orderItemService;

    /** 客户服务 */
    private final MemberService memberService;

    /** 商品规格服务 */
    private final GoodsSkuService goodsSkuService;

    /** 消息主题配置 */
    private final MessageTopicProperties messageTopicProperties;

    /** 应用事件发布器 */
    private final ApplicationEventPublisher applicationEventPublisher;

    @Override
    public boolean updateStoreName(String storeId, String storeName) {
        if (CharSequenceUtil.isBlank(storeId)) {
            return false;
        }
        return memberEvaluationMapper.update(null, Wrappers.<MemberEvaluation>lambdaUpdate()
                .eq(MemberEvaluation::getStoreId, storeId)
                .set(MemberEvaluation::getStoreName, storeName)) > 0;
    }

    @Override
    public IPage<MemberEvaluation> managerQuery(EvaluationQueryParams queryParams) {
        // 获取评价分页
        return memberEvaluationMapper.selectPage(PageUtil.initPage(queryParams), queryParams.queryWrapper());
    }

    @Override
    public IPage<MemberEvaluationListVO> queryPage(EvaluationQueryParams evaluationQueryParams) {
        return memberEvaluationMapper.getMemberEvaluationList(PageUtil.initPage(evaluationQueryParams), evaluationQueryParams.queryWrapper());
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public MemberEvaluationDTO addMemberEvaluation(MemberEvaluationDTO memberEvaluationDTO, Boolean isSelf) {
        // 获取子订单信息
        OrderItem orderItem = orderItemService.getBySn(memberEvaluationDTO.getOrderItemSn());

        if (orderItem == null) {
            throw new ServiceException(ResultCode.ORDER_ITEM_NOT_EXIST);
        }

        // 获取订单信息
        Order order = orderMapper.selectOne(new LambdaQueryWrapper<Order>().eq(Order::getSn, orderItem.getOrderSn()));

        if (order == null) {
            throw new ServiceException(ResultCode.ORDER_NOT_EXIST);
        }

        // 检测是否可以添加客户评价
        Member member;

        checkMemberEvaluation(orderItem, order);

        if (Boolean.TRUE.equals(isSelf)) {
            // 自我评价商品时，获取当前登录用户信息
            member = memberService.getUserInfo();
        } else {
            // 获取用户信息 非自己评价时，读取数据库
            member = memberService.getById(order.getMemberId());
            if (member == null) {
                throw new ServiceException(ResultCode.USER_NOT_EXIST);
            }
        }

        // 获取商品信息
        GoodsSku goodsSku = goodsSkuService.getGoodsSkuByIdFromCache(memberEvaluationDTO.getSkuId());

        if (goodsSku == null) {
            throw new ServiceException(ResultCode.GOODS_NOT_EXIST);
        }

        // 新增用户评价
        MemberEvaluation memberEvaluation = new MemberEvaluation(memberEvaluationDTO, goodsSku, member, order);
        // 过滤商品咨询敏感词
        memberEvaluation.setContent(SensitiveWordsHelper.filter(SensitiveFilterScene.EVALUATION, memberEvaluation.getContent()));
        // 添加评价
        memberEvaluationMapper.insert(memberEvaluation);

        // 修改订单货物评价状态为已评价
        orderItemService.updateCommentStatus(orderItem.getSn(), CommentStatusEnum.FINISHED);
        // 发送商品评价消息
        applicationEventPublisher.publishEvent(new TransactionCommitSendMQEvent("同步商品评价消息",
                messageTopicProperties.getGoodsTopic(), GoodsTagsEnum.GOODS_COMMENT_COMPLETE.name(), JSONUtil.toJsonStr(memberEvaluation)));
        return memberEvaluationDTO;
    }

    @Override
    public MemberEvaluationVO queryById(String id) {
        MemberEvaluation evaluation = memberEvaluationMapper.selectById(id);
        return evaluation == null ? null : new MemberEvaluationVO(evaluation);
    }

    @Override
    public boolean updateStatus(String id, String status) {
        UpdateWrapper<MemberEvaluation> updateWrapper = Wrappers.update();
        updateWrapper.eq("id", id);
        updateWrapper.set("status", status.equals(SwitchEnum.OPEN.name()) ? SwitchEnum.OPEN.name() : SwitchEnum.CLOSE.name());
        return memberEvaluationMapper.update(null, updateWrapper) > 0;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updateTop(String id, Boolean top) {
        // 取消置顶时，只更新当前评论。
        if (!Boolean.TRUE.equals(top)) {
            LambdaUpdateWrapper<MemberEvaluation> updateWrapper = Wrappers.lambdaUpdate();
            updateWrapper.eq(MemberEvaluation::getId, id);
            updateWrapper.set(MemberEvaluation::getTop, false);
            return memberEvaluationMapper.update(null, updateWrapper) > 0;
        }

        MemberEvaluation memberEvaluation = memberEvaluationMapper.selectById(id);
        if (memberEvaluation == null) {
            return false;
        }

        // 同一商品只能保留一条置顶评论，先清空其他评论的置顶状态。
        LambdaUpdateWrapper<MemberEvaluation> cancelTopWrapper = Wrappers.lambdaUpdate();
        cancelTopWrapper.eq(MemberEvaluation::getGoodsId, memberEvaluation.getGoodsId());
        cancelTopWrapper.eq(MemberEvaluation::getDeleteFlag, false);
        cancelTopWrapper.ne(MemberEvaluation::getId, id);
        cancelTopWrapper.set(MemberEvaluation::getTop, false);
        memberEvaluationMapper.update(null, cancelTopWrapper);

        // 最后再将当前评论设为置顶。
        LambdaUpdateWrapper<MemberEvaluation> topWrapper = Wrappers.lambdaUpdate();
        topWrapper.eq(MemberEvaluation::getId, id);
        topWrapper.set(MemberEvaluation::getTop, true);
        return memberEvaluationMapper.update(null, topWrapper) > 0;
    }

    @Override
    public boolean delete(String id) {
        LambdaUpdateWrapper<MemberEvaluation> updateWrapper = Wrappers.lambdaUpdate();
        updateWrapper.set(MemberEvaluation::getDeleteFlag, true);
        updateWrapper.eq(MemberEvaluation::getId, id);
        return memberEvaluationMapper.update(null, updateWrapper) > 0;
    }

    @Override
    public boolean reply(String id, String reply, String replyImage) {
        UpdateWrapper<MemberEvaluation> updateWrapper = Wrappers.update();
        updateWrapper.set("reply_status", true);
        updateWrapper.set("reply", SensitiveWordsHelper.filter(SensitiveFilterScene.EVALUATION, reply));
        if (CharSequenceUtil.isNotEmpty(replyImage)) {
            updateWrapper.set("have_reply_image", true);
            updateWrapper.set("reply_image", replyImage);
        }
        updateWrapper.eq("id", id);
        AuthUser currentUser = UserContext.getCurrentUser();
        if (currentUser != null && UserEnums.STORE.equals(currentUser.getRole())) {
            updateWrapper.eq("store_id", UserContext.requireCurrentStoreId());
        }
        return memberEvaluationMapper.update(null, updateWrapper) > 0;
    }

    @Override
    public EvaluationNumberVO getEvaluationNumber(String goodsId) {
        EvaluationNumberVO evaluationNumberVO = new EvaluationNumberVO();
        List<Map<String, Object>> list = memberEvaluationMapper.getEvaluationNumber(goodsId);

        Integer good = 0;
        Integer moderate = 0;
        Integer worse = 0;
        for (Map<String, Object> map : list) {
            if (map.get("grade").equals(EvaluationGradeEnum.GOOD.name())) {
                good = Integer.valueOf(map.get("num").toString());
            } else if (map.get("grade").equals(EvaluationGradeEnum.MODERATE.name())) {
                moderate = Integer.valueOf(map.get("num").toString());
            } else if (map.get("grade").equals(EvaluationGradeEnum.WORSE.name())) {
                worse = Integer.valueOf(map.get("num").toString());
            }
        }
        evaluationNumberVO.setAll(good + moderate + worse);
        evaluationNumberVO.setGood(good);
        evaluationNumberVO.setModerate(moderate);
        evaluationNumberVO.setWorse(worse);
        Long haveImage = memberEvaluationMapper.selectCount(new QueryWrapper<MemberEvaluation>()
                .eq("have_image", 1)
                .eq("status", SwitchEnum.OPEN.name())
                .eq("goods_id", goodsId));
        evaluationNumberVO.setHaveImage(haveImage == null ? 0L : haveImage);

        return evaluationNumberVO;
    }

    @Override
    public long todayMemberEvaluation() {
        Long total = memberEvaluationMapper.selectCount(new LambdaQueryWrapper<MemberEvaluation>().ge(MemberEvaluation::getCreateTime, DateUtil.beginOfDay(new DateTime())));
        return total == null ? 0L : total;
    }

    @Override
    public long getWaitReplyNum() {
        QueryWrapper<MemberEvaluation> queryWrapper = Wrappers.query();
        AuthUser currentUser = UserContext.getCurrentUser();
        if (currentUser != null && UserEnums.STORE.equals(currentUser.getRole())) {
            queryWrapper.eq("store_id", UserContext.requireCurrentStoreId());
        }
        queryWrapper.eq("reply_status", false);
        Long total = memberEvaluationMapper.selectCount(queryWrapper);
        return total == null ? 0L : total;
    }

    @Override
    public long getEvaluationCount(EvaluationQueryParams evaluationQueryParams) {
        Long total = memberEvaluationMapper.selectCount(evaluationQueryParams.queryWrapper());
        return total == null ? 0L : total;
    }

    @Override
    public List<Map<String, Object>> memberEvaluationNum(DateTime startDate, DateTime endDate) {
        return memberEvaluationMapper.memberEvaluationNum(new QueryWrapper<MemberEvaluation>()
                .between("create_time", startDate, endDate));
    }

    @Override
    public StoreRatingVO getStoreRatingVO(String storeId, String status) {
        String effectiveStatus = CharSequenceUtil.isNotBlank(status) ? status : SwitchEnum.OPEN.name();
        LambdaQueryWrapper<MemberEvaluation> lambdaQueryWrapper = Wrappers.lambdaQuery();
        lambdaQueryWrapper.eq(MemberEvaluation::getStoreId, storeId);
        lambdaQueryWrapper.eq(MemberEvaluation::getStatus, effectiveStatus);
        return memberEvaluationMapper.getStoreRatingVO(lambdaQueryWrapper);
    }

    /**
     * 检测客户评价
     *
     * @param orderItem 子订单
     * @param order     订单
     */
    private void checkMemberEvaluation(OrderItem orderItem, Order order) {
        // 根据子订单编号判断是否评价过
        if (CommentStatusEnum.FINISHED.name().equals(orderItem.getCommentStatus())) {
            throw new ServiceException(ResultCode.EVALUATION_DOUBLE_ERROR);
        }

        // 判断是否是当前客户的订单
        if (UserContext.getCurrentUser() != null && !order.getMemberId().equals(UserContext.getCurrentUser().getId())) {
            throw new ServiceException(ResultCode.ORDER_NOT_USER);
        }
    }

}
