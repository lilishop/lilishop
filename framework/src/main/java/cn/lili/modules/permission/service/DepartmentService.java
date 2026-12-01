package cn.lili.modules.permission.service;

import cn.lili.common.vo.SearchVO;
import cn.lili.modules.permission.entity.dos.Department;
import cn.lili.modules.permission.entity.vo.DepartmentVO;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;

import java.util.List;

/**
 * 部门业务层
 *
 * @author Chopper
 * @since 2020/11/17 3:43 下午
 */
public interface DepartmentService {

    /**
     * 按主键查询部门
     *
     * @param id 部门 ID
     * @return 部门实体
     */
    Department getById(String id);

    /**
     * 查询全部部门列表
     *
     * @return 部门列表
     */
    List<Department> list();

    /**
     * 新增部门
     *
     * @param department 部门实体
     * @return 是否保存成功
     */
    boolean save(Department department);

    /**
     * 按主键更新部门
     *
     * @param department 部门实体
     * @return 是否更新成功
     */
    boolean updateById(Department department);

    /**
     * 获取部门树
     *
     * @param initWrapper 查询条件
     * @return 部门树
     */
    List<DepartmentVO> tree(QueryWrapper<Department> initWrapper);

    /**
     * 获取部门树（由 service 内部构造查询条件）
     *
     * @param entity   查询参数
     * @param searchVO 查询条件
     * @return 树结构结果
     */
    List<DepartmentVO> tree(Department entity, SearchVO searchVO);

    /**
     * 删除部门（部门下存在管理员时禁止删除，否则同步清理部门角色关联）
     *
     * @param ids 待删除的部门主键列表
     */
    void deleteByIds(List<String> ids);
}
