package cn.lili.modules.page.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.page.entity.dos.PageData;
import cn.lili.modules.page.entity.dto.PageDataDTO;
import cn.lili.modules.page.entity.vos.PageDataListVO;
import cn.lili.modules.page.entity.vos.PageDataVO;
import com.baomidou.mybatisplus.core.metadata.IPage;

/**
 * 页面数据业务层
 *
 * @author Bulbasaur
 * @since 2020/12/11 9:15
 */
public interface PageDataService {

    /**
     * 根据 ID 查询页面数据
     *
     * @param id 页面数据 ID
     * @return 页面数据，不存在时返回 null
     */
    PageData getById(String id);

    /**
     * 添加店铺页面
     * 用于初次开店，生成店铺首页
     *
     * @param storeId 店铺ID
     */
    void addStorePageData(String storeId);

    /**
     * 添加页面
     *
     * @param pageData 页面数据
     * @return 页面数据
     */
    PageData addPageData(PageData pageData);

    /**
     * 修改页面
     *
     * @param pageData 页面数据
     * @return 页面数据
     */
    PageData updatePageData(PageData pageData);

    /**
     * 发布页面
     *
     * @param id 页面ID
     * @return 页面数据
     */
    PageData releasePageData(String id);

    /**
     * 删除页面
     *
     * @param id 页面ID
     * @return 操作状态
     */
    boolean removePageData(String id);

    /**
     * 获取页面
     *
     * @param pageDataDTO 页面数据DTO
     * @return 页面数据VO
     */
    PageDataVO getPageData(PageDataDTO pageDataDTO);

    /**
     * 页面分页
     *
     * @param pageVO      分页
     * @param pageDataDTO 页面数据DTO
     * @return 页面数据分页
     */
    IPage<PageDataListVO> getPageDataList(PageVO pageVO, PageDataDTO pageDataDTO);

    /**
     * 查询当前店铺归属的装修页面。
     *
     * @param storeId 店铺 ID
     * @param id      页面 ID
     * @return 属于当前店铺的页面，不存在或非本店返回 null
     */
    PageData getStorePageData(String storeId, String id);

    /**
     * 校验装修页面是否归属指定店铺，非本店页面抛出权限异常。
     *
     * @param storeId 店铺 ID
     * @param id      页面 ID
     */
    void checkStoreAuthority(String storeId, String id);

    /**
     * 获取专题页面数据（根据专题名称查询）
     *
     * @param name 专题名称
     * @return 专题页面数据
     */
    PageData getSpecialByName(String name);

    /**
     * 获取专题页面数据（根据主键查询）
     *
     * @param id 专题页面ID
     * @return 专题页面数据
     */
    PageData getSpecial(String id);
}
