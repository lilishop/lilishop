package cn.lili.modules.permission.service;

import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.security.token.Token;
import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.SearchVO;
import cn.lili.modules.permission.entity.dos.AdminUser;
import cn.lili.modules.permission.entity.dto.AdminUserDTO;
import cn.lili.modules.permission.entity.vo.AdminUserVO;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import org.springframework.cache.annotation.CacheConfig;

import java.util.List;

/**
 * 用户业务层
 *
 * @author Chopper
 * @since 2020/11/17 3:42 下午
 */
@CacheConfig(cacheNames = "{adminuser}")
public interface AdminUserService {

    /**
     * 按主键查询管理员
     *
     * @param id 管理员 ID
     * @return 管理员实体
     */
    AdminUser getById(String id);

    /**
     * 按主键更新管理员信息
     *
     * @param adminUser 管理员实体
     * @return 是否更新成功
     */
    boolean updateById(AdminUser adminUser);

    /**
     * 获取管理员分页
     *
     * @param initPage    分页参数
     * @param initWrapper 查询条件
     * @return 管理员分页结果
     */
    IPage<AdminUserVO> adminUserPage(Page<AdminUser> initPage, QueryWrapper<AdminUser> initWrapper);

    /**
     * 多条件分页获取用户列表（由 service 内部构造查询条件）
     *
     * @param adminUserDTO 查询参数
     * @param searchVO     查询条件
     * @param pageVO       分页参数
     * @return 分页结果
     */
    IPage<AdminUserVO> adminUserPage(AdminUserDTO adminUserDTO, SearchVO searchVO, PageVO pageVO);

    /**
     * 通过用户名获取用户
     *
     * @param username 用户名
     * @return 管理员实体
     */
    AdminUser findByUsername(String username);

    /**
     * 更新管理员
     *
     * @param adminUser 管理员实体
     * @param roles     角色 ID 集合
     * @return 是否更新成功
     */
    boolean updateAdminUser(AdminUser adminUser, List<String> roles);

    /**
     * 修改管理员密码
     *
     * @param password    旧密码
     * @param newPassword 新密码
     */
    void editPassword(String password, String newPassword);

    /**
     * 重置密码
     *
     * @param ids id集合
     */
    void resetPassword(List<String> ids);

    /**
     * 新增管理员
     *
     * @param adminUser 管理员参数
     * @param roles     角色 ID 集合
     */
    void saveAdminUser(AdminUserDTO adminUser, List<String> roles);

    /**
     * 彻底删除
     *
     * @param ids 管理员 ID 集合
     */
    void deleteCompletely(List<String> ids);

    /**
     * 用户登录
     *
     * @param username 用户名
     * @param password 密码
     * @return token
     */
    Token login(String username, String password);

    /**
     * 刷新token
     *
     * @param refreshToken 刷新令牌
     * @return token
     */
    Token refreshToken(String refreshToken);

    /**
     * 登出
     *
     * @param userEnums token角色类型
     */
    void logout(UserEnums userEnums);

    /**
     * 登出
     *
     * @param adminUserIds 用户id
     */
    void logout(List<String> adminUserIds);
}
