package cn.lili.modules.member.service;

import cn.lili.common.vo.SearchVO;
import cn.lili.modules.member.entity.dos.StoreDepartment;
import cn.lili.modules.member.entity.vo.StoreDepartmentVO;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;

import java.io.Serializable;
import java.util.List;

/**
 * 店铺部门业务层
 *
 * @author Chopper
 * @since 2020/11/17 3:43 下午
 */
public interface StoreDepartmentService {

    /**
     * 根据主键查询店铺部门
     *
     * @param id 主键
     * @return 店铺部门
     */
    StoreDepartment getById(Serializable id);

    /**
     * 新增店铺部门
     *
     * @param entity 店铺部门实体
     * @return 是否成功
     */
    boolean save(StoreDepartment entity);

    /**
     * 获取部门树
     *
     * @param initWrapper
     * @return
     */
    List<StoreDepartmentVO> tree(QueryWrapper<StoreDepartment> initWrapper);

    /**
     * 获取店铺部门树（由 service 内部构造查询条件）
     *
     * @param entity 查询参数
     * @param searchVO 查询条件
     * @return 树结构结果
     */
    List<StoreDepartmentVO> tree(StoreDepartment entity, SearchVO searchVO);

    /**
     * 删除部门
     *
     * @param ids
     */
    void deleteByIds(List<String> ids);

    /**
     * 更新店铺部门
     *
     * @param storeDepartment 店铺部门
     * @return
     */
    Boolean update(StoreDepartment storeDepartment);
}
