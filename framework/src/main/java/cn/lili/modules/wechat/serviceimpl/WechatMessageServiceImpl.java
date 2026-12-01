package cn.lili.modules.wechat.serviceimpl;

import cn.hutool.http.HttpUtil;
import cn.lili.common.enums.ClientTypeEnum;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.utils.HttpUtils;
import cn.lili.modules.message.entity.enums.NoticeMessageNodeEnum;
import cn.lili.modules.order.order.entity.enums.OrderStatusEnum;
import cn.lili.modules.wechat.entity.dos.WechatMessage;
import cn.lili.modules.wechat.entity.enums.WechatMessageItemEnums;
import cn.lili.modules.wechat.mapper.WechatMessageMapper;
import cn.lili.modules.wechat.service.WechatMessageService;
import cn.lili.modules.wechat.util.WechatAccessTokenUtil;
import cn.lili.modules.wechat.util.WechatMessageUtil;
import com.alibaba.fastjson2.JSON;
import com.alibaba.fastjson2.JSONObject;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.AllArgsConstructor;
import lombok.Data;
import lombok.NoArgsConstructor;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;

import java.util.ArrayList;
import java.util.Collection;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * 微信模版消息（公众号） 业务实现
 *
 * @author Chopper
 */
@Service
@Slf4j
@RequiredArgsConstructor
public class WechatMessageServiceImpl implements WechatMessageService {

    /** 设置行业接口 */
    private static final String SET_INDUSTRY = "https://api.weixin.qq.com/cgi-bin/template/api_set_industry?access_token=";
    /** get 获取所有的模版 */
    private static final String ALL_MSG_TPL = "https://api.weixin.qq.com/cgi-bin/template/get_all_private_template?access_token=";
    /** post 添加模版 */
    private static final String ADD_TPL = "https://api.weixin.qq.com/cgi-bin/template/api_add_template?access_token=";

    /** 微信公众号模板消息数据访问 */
    private final WechatMessageMapper wechatMessageMapper;
    /** 微信访问令牌工具 */
    private final WechatAccessTokenUtil wechatAccessTokenUtil;

    @Override
    public WechatMessage getById(String id) {
        return wechatMessageMapper.selectById(id);
    }

    @Override
    public WechatMessage getOne(Wrapper<WechatMessage> queryWrapper, boolean throwEx) {
        return wechatMessageMapper.selectOne(queryWrapper, throwEx);
    }

    @Override
    public IPage<WechatMessage> page(IPage<WechatMessage> page) {
        return wechatMessageMapper.selectPage(page, null);
    }

    @Override
    public boolean save(WechatMessage entity) {
        return wechatMessageMapper.insert(entity) > 0;
    }

    @Override
    public boolean updateById(WechatMessage entity) {
        return wechatMessageMapper.updateById(entity) > 0;
    }

    @Override
    public boolean removeByIds(Collection<String> ids) {
        if (ids == null || ids.isEmpty()) {
            return false;
        }
        return wechatMessageMapper.deleteByIds(ids) > 0;
    }

    @Override
    public void init() {
        try {
            wechatMessageMapper.deleteAll();

            //获取token
            String accessToken = wechatAccessTokenUtil.cgiAccessToken(ClientTypeEnum.H5);


            //设置行业
            Map<String, Object> setIndustryParams = new HashMap<>(16);
            //互联网/电子商务
            setIndustryParams.put("industry_id1", 1);
            //通信与运营商
            setIndustryParams.put("industry_id2", 5);
            String context = HttpUtils.doPostWithJson(SET_INDUSTRY + accessToken, setIndustryParams);

            log.info("设置模版请求{},设置行业响应：{}", setIndustryParams, context);
            // 获取已有模版并校验接口状态
            context = HttpUtil.get(ALL_MSG_TPL + accessToken);
            JSONObject jsonObject = JSON.parseObject(context);

            log.info("获取全部模版：{}", context);
            WechatMessageUtil.wechatHandler(jsonObject);

            //加入数据
            List<WechatMessageData> tmpList = initData();
            tmpList.forEach(tplData -> {
                WechatMessage wechatMessage = new WechatMessage();
                Map<String, Object> params = new HashMap<>(1);
                params.put("template_id_short", tplData.getMsgId());
                String message = HttpUtils.doPostWithJson(ADD_TPL + accessToken, params);
                log.info("添加模版请求:{},添加模版响应：{}", params, message);
                JSONObject tplContent = JSON.parseObject(message);
                WechatMessageUtil.wechatHandler(tplContent);

                //如果包含模版id则进行操作，否则抛出异常
                if (tplContent.containsKey("template_id")) {
                    wechatMessage.setCode(tplContent.getString("template_id"));
                } else {
                    throw new ServiceException(ResultCode.WECHAT_MP_MESSAGE_TMPL_ERROR);
                }

                wechatMessage.setName(tplData.getName());
                wechatMessage.setFirst(tplData.getFirst());
                wechatMessage.setRemark(tplData.getRemark());
                wechatMessage.setKeywords(tplData.getKeyWord());
                wechatMessage.setEnable(true);
                wechatMessage.setOrderStatus(tplData.getOrderStatus().name());
                wechatMessage.setSceneCode(tplData.getSceneCode());
                wechatMessageMapper.insert(wechatMessage);
            });
        } catch (Exception e) {
            log.error("初始化微信消息异常", e);
        }
    }


    /**
     * 初始化数据
     *
     * @return
     */
    private List<WechatMessageData> initData() {
        List<WechatMessageData> msg = new ArrayList<>();
        //新订单消息提示
        msg.add(new WechatMessageData(
                "订单支付成功通知",
                "订单支付成功通知",
                "如有问题，请联系在线客服",
                "OPENTM207498902",
                WechatMessageItemEnums.MEMBER_NAME.name() + "," + WechatMessageItemEnums.ORDER_SN.name() + "," +
                        WechatMessageItemEnums.PRICE.name() + "," + WechatMessageItemEnums.GOODS_INFO.name(),
                OrderStatusEnum.UNDELIVERED,
                NoticeMessageNodeEnum.ORDER_PAY_SUCCESS.name()));
        //已发货
        msg.add(new WechatMessageData(
                "订单发货",
                "您的订单已发货",
                "如有问题，请联系在线客服",
                "OPENTM200565259",
                WechatMessageItemEnums.ORDER_SN.name() + "," +
                        WechatMessageItemEnums.LOGISTICS_NAME.name() + "," + WechatMessageItemEnums.LOGISTICS_NO.name(),
                OrderStatusEnum.DELIVERED,
                NoticeMessageNodeEnum.ORDER_DELIVER.name()));

        //已完成
        msg.add(new WechatMessageData(
                "订单完成",
                "您的订单已完成，是否有什么想对掌柜说的话呢",
                "诚邀您来评价，评价还赠送积分哦",
                "OPENTM416131050",
                WechatMessageItemEnums.MEMBER_NAME.name() + "," + WechatMessageItemEnums.ORDER_SN.name() + "," +
                        WechatMessageItemEnums.PRICE.name() + "," + WechatMessageItemEnums.GOODS_INFO.name(),
                OrderStatusEnum.COMPLETED,
                NoticeMessageNodeEnum.ORDER_COMPLETE.name()));

        return msg;
    }

}

@Data
@AllArgsConstructor
@NoArgsConstructor
class WechatMessageData {

    /**
     * 名称
     */
    String name;
    /**
     * 首部信息
     */
    String first;
    /**
     * 备注信息
     */
    String remark;
    /**
     * 微信消息id
     */
    String msgId;

    /**
     * 消息内容
     */
    String keyWord;

    /**
     * 处于什么状态发送
     */
    OrderStatusEnum orderStatus;

    /**
     * 与站内信场景一致，对应 {@link cn.lili.modules.message.entity.enums.NoticeMessageNodeEnum#name()}
     */
    String sceneCode;

}