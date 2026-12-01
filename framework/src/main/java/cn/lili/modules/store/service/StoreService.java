package cn.lili.modules.store.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.member.entity.dto.CollectionDTO;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.store.entity.dto.*;
import cn.lili.modules.store.entity.vos.StoreSearchParams;
import cn.lili.modules.store.entity.vos.StoreVO;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.Collection;
import java.util.List;

/**
 * 店铺业务层
 *
 * @author pikachu
 * @since 2020/11/18 11:45 上午
 */
public interface StoreService {

    /**
     * 按主键查询店铺
     *
     * @param id 店铺 ID
     * @return 店铺实体
     */
    Store getById(String id);

    /**
     * 按主键集合批量查询店铺
     *
     * @param ids 店铺 ID 集合
     * @return 店铺列表
     */
    List<Store> listByIds(Collection<String> ids);

    /**
     * 更新店铺三项动态评分
     *
     * @param storeId          店铺 ID
     * @param descriptionScore 描述相符评分
     * @param deliveryScore    物流服务评分
     * @param serviceScore     服务态度评分
     * @return 是否更新成功
     */
    boolean updateStoreRating(String storeId, String descriptionScore, String deliveryScore, String serviceScore);

    /**
     * 分页条件查询
     * 用于展示店铺列表
     *
     * @param entity
     * @return
     */
    IPage<StoreVO> findByConditionPage(StoreSearchParams entity, PageVO page);

    /**
     * 获取当前登录店铺信息
     *
     * @return 店铺信息DO
     */
    StoreVO getStoreDetail();

    /**
     * 增加店铺
     * 用于后台添加店铺
     *
     * @param adminStoreApplyDTO 后台添加店铺信息
     * @return 店铺
     */
    Store add(AdminStoreApplyDTO adminStoreApplyDTO);

    /**
     * 编辑店铺
     *
     * @param storeEditDTO 店铺修改信息
     * @return 店铺
     */
    Store edit(StoreEditDTO storeEditDTO);

    /**
     * 审核店铺
     *
     * @param id     店铺ID
     * @param passed 审核结果
     * @return 操作结果
     */
    boolean audit(String id, Integer passed);

    /**
     * 关闭店铺
     *
     * @param id 店铺ID
     * @return 店铺
     */
    boolean disable(String id);

    /**
     * 开启店铺
     *
     * @param id 店铺ID
     * @return 操作状态
     */
    boolean enable(String id);

    /**
     * 申请店铺第一步
     * 设置店铺公司信息，如果没有店铺新建店铺
     *
     * @param storeCompanyDTO 店铺公司信息
     * @return 店铺
     */
    boolean applyFirstStep(StoreCompanyDTO storeCompanyDTO);

    /**
     * 申请店铺第二步
     *
     * @param storeBankDTO 店铺银行信息
     * @return 店铺
     */
    boolean applySecondStep(StoreBankDTO storeBankDTO);

    /**
     * 申请店铺第三步
     * 设置店铺信息，经营范围
     *
     * @param storeOtherInfoDTO 店铺其他信息
     * @return 店铺
     */
    boolean applyThirdStep(StoreOtherInfoDTO storeOtherInfoDTO);


    /**
     * 更新店铺商品数量
     *
     * @param storeId 店铺ID
     * @param num     商品数量
     */
    void updateStoreGoodsNum(String storeId, Long num);

    /**
     * 更新店铺收藏数量
     *
     * @param collectionDTO 收藏信息
     */
    void updateStoreCollectionNum(CollectionDTO collectionDTO);

    /**
     * 重新生成所有店铺
     */
    void storeToClerk();

    /**
     * 店铺获取该客户的访问记录
     * @param memberId 客户Id
     * @return
     */
    List<GoodsSku> getToMemberHistory(String memberId);

    /**
     * 获取启用中的店铺列表
     *
     * @return 店铺列表（store_disable=OPEN）
     */
    List<Store> listOpenStores();

    /**
     * 获取自营店铺 ID 列表
     *
     * @return 自营店铺 ID 列表
     */
    List<String> listSelfOperatedStoreIds();

    /**
     * 根据客户ID获取店铺信息
     *
     * @param memberId 客户ID
     * @return 店铺信息（若不存在返回 null）
     */
    Store getStoreByMemberId(String memberId);
}
