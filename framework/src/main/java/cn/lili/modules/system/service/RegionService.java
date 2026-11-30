package cn.lili.modules.system.service;

import cn.lili.modules.system.entity.dos.Region;
import cn.lili.modules.system.entity.vo.RegionVO;
import org.springframework.cache.annotation.CacheConfig;
import org.springframework.cache.annotation.CacheEvict;
import org.springframework.cache.annotation.Cacheable;

import java.util.List;
import java.util.Map;

/**
 * 行政地区业务层
 *
 * @author Chopper
 * @since 2020/12/2 11:11
 */
@CacheConfig(cacheNames = "{regions}")
public interface RegionService {

    /**
     * 根据 ID 查询行政地区
     *
     * @param id 地区 ID
     * @return 行政地区实体，不存在时返回 null
     */
    Region getById(String id);

    /**
     * 同步行政数据
     *
     * @param url 同步请求地址
     */
    void synchronizationData(String url);

    /**
     * 获取地区列表
     *
     * @param id 地区ID
     * @return 地区列表
     */
    @Cacheable(key = "#id")
    List<Region> getItem(String id);

    /**
     * 根据最后一级名称获取改所有上级地区id
     *
     * @param lastName 最后一级名称
     * @return 全部地区id
     */
    String getItemByLastName(String lastName);

    /**
     * 根据地址获取地区ID
     *
     * @param cityCode 城市编码
     * @param townName 镇名
     * @return 地区信息
     */
    Map<String, Object> getRegion(String cityCode, String townName);

    /**
     * 获取所有的省-市
     *
     * @return 省市树形列表
     */
    @Cacheable(key = "'ALL_CITY'")
    List<RegionVO> getAllCity();

    /**
     * 更新地区信息并清空地区缓存
     *
     * @param region 地区实体
     * @return 是否更新成功
     */
    @CacheEvict(allEntries = true)
    boolean updateById(Region region);

    /**
     * 新增地区信息并清空地区缓存
     *
     * @param region 地区实体
     * @return 是否保存成功
     */
    @CacheEvict(allEntries = true)
    boolean save(Region region);

    /**
     * 批量删除地区信息并清空地区缓存
     *
     * @param idList 地区 ID 列表
     * @return 是否删除成功
     */
    @CacheEvict(allEntries = true)
    boolean removeByIds(List<String> idList);
}
