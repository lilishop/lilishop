package cn.lili.modules.goods.serviceimpl;

import cn.hutool.core.convert.Convert;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.goods.entity.dos.Commodity;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.dto.CommodityDTO;
import cn.lili.modules.goods.entity.enums.GoodsAuthEnum;
import cn.lili.modules.goods.entity.vos.CommodityVO;
import cn.lili.modules.goods.mapper.CommodityMapper;
import cn.lili.modules.goods.service.CommodityService;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.goods.util.WechatLivePlayerUtil;
import cn.lili.mybatis.util.PageUtil;
import com.alibaba.fastjson2.JSON;
import com.alibaba.fastjson2.JSONArray;
import com.alibaba.fastjson2.JSONObject;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.List;
import java.util.Objects;

/**
 * 直播商品业务层实现
 *
 * @author Bulbasaur
 * @since 2021/5/17 11:16 上午
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class CommodityServiceImpl implements CommodityService {

    /** 直播商品数据访问 */
    private final CommodityMapper commodityMapper;

    /** 微信小程序直播工具 */
    private final WechatLivePlayerUtil wechatLivePlayerUtil;

    /** 商品SKU服务 */
    private final GoodsSkuService goodsSkuService;

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean addCommodity(List<Commodity> commodityList) {
        String storeId = UserContext.requireCurrentStoreId();
        for (Commodity commodity : commodityList) {
            // 检测直播商品
            checkCommodity(commodity);
            commodity.setStoreId(storeId);
            // 添加直播商品
            JSONObject json = wechatLivePlayerUtil.addGoods(commodity);
            if (!"0".equals(json.getString("errcode"))) {
                log.error(json.getString("errmsg"));
                throw new ServiceException(ResultCode.COMMODITY_ERROR);
            }
            commodity.setLiveGoodsId(Convert.toInt(json.getString("goodsId")));
            commodity.setAuditId(json.getString("auditId"));
            // 默认为待审核状态
            commodity.setAuditStatus("0");
            commodityMapper.insert(commodity);
        }
        return true;
    }

    @Override
    public boolean deleteCommodity(String goodsId) {
        AuthUser currentUser = UserContext.getCurrentUser();
        if (currentUser == null || (currentUser.getRole().equals(UserEnums.STORE) && currentUser.getStoreId() == null)) {
            throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
        }
        JSONObject json = wechatLivePlayerUtil.deleteGoods(goodsId);
        if ("0".equals(json.getString("errcode"))) {
            return commodityMapper.delete(Wrappers.<Commodity>lambdaQuery()
                    .eq(Commodity::getLiveGoodsId, goodsId)
                    .eq(Commodity::getStoreId, currentUser.getStoreId())) > 0;
        }
        return false;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void getGoodsWareHouse() {
        // 查询审核中的商品
        List<String> goodsIdList = commodityMapper.getAuditCommodity();
        if (!goodsIdList.isEmpty()) {
            // 同步状态
            JSONObject json = wechatLivePlayerUtil.getGoodsWareHouse(goodsIdList);
            // 修改状态
            JSONArray goodsArray = json.getJSONArray("goods");
            List<CommodityDTO> commodityDTOList = JSON.parseArray(JSON.toJSONString(goodsArray), CommodityDTO.class);
            for (CommodityDTO commodityDTO : commodityDTOList) {
                // 修改审核状态
                commodityMapper.update(null, Wrappers.<Commodity>lambdaUpdate()
                        .eq(Commodity::getLiveGoodsId, commodityDTO.getGoods_id())
                        .set(Commodity::getAuditStatus, commodityDTO.getAudit_status()));
            }
        }
    }

    @Override
    public IPage<CommodityVO> commodityList(PageVO pageVO, String name, String auditStatus) {
        return commodityMapper.commodityVOList(PageUtil.initPage(pageVO),
                new QueryWrapper<CommodityVO>().like(name != null, "c.name", name)
                        .eq(auditStatus != null, "c.audit_status", auditStatus)
                        .eq(Objects.requireNonNull(UserContext.getCurrentUser()).getRole().equals(UserEnums.STORE), "c.store_id", UserContext.requireCurrentStoreId())
                        .orderByDesc("create_time"));
    }

    @Override
    public List<Commodity> getCommodityByRoomId(Integer roomId) {
        return commodityMapper.getCommodityByRoomId(roomId);
    }

    @Override
    public List<String> getSimpleCommodityByRoomId(Integer roomId) {
        return commodityMapper.getSimpleCommodityByRoomId(roomId);
    }

    /**
     * 校验直播商品对应的SKU审核状态及是否重复添加
     *
     * @param commodity 直播商品信息
     */
    private void checkCommodity(Commodity commodity) {
        // 商品是否审核通过
        GoodsSku goodsSku = goodsSkuService.getById(commodity.getSkuId());
        if (!goodsSku.getAuthFlag().equals(GoodsAuthEnum.PASS.name())) {
            throw new ServiceException(goodsSku.getGoodsName() + " 未审核通过，不能添加直播商品");
        }
        // 是否已添加规格商品
        if (commodityMapper.selectCount(Wrappers.<Commodity>lambdaQuery().eq(Commodity::getSkuId, commodity.getSkuId())) > 0) {
            throw new ServiceException(goodsSku.getGoodsName() + " 已添加规格商品，无法重复增加");
        }
    }

}
