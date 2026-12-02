package cn.lili.modules.member.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.member.entity.dos.Clerk;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.entity.dto.ClerkAddDTO;
import cn.lili.modules.member.entity.dto.ClerkEditDTO;
import cn.lili.modules.member.entity.dto.ClerkQueryDTO;
import cn.lili.modules.member.entity.vo.ClerkVO;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.io.Serializable;
import java.util.Collection;
import java.util.List;

/**
 * 店员业务层
 *
 * @author wget
 * @title: ClerkService
 * @projectName lilishop
 * @date 2021/12/28 7:42 下午
 */
public interface ClerkService {

    /**
     * 根据主键查询店员
     *
     * @param id 主键
     * @return 店员
     */
    Clerk getById(Serializable id);

    /**
     * 按条件查询单个店员
     *
     * @param queryWrapper 查询条件
     * @return 店员
     */
    Clerk getOne(Wrapper<Clerk> queryWrapper);

    /**
     * 按条件查询店员列表
     *
     * @param queryWrapper 查询条件
     * @return 店员列表
     */
    List<Clerk> list(Wrapper<Clerk> queryWrapper);

    /**
     * 按条件删除店员
     *
     * @param queryWrapper 删除条件
     * @return 是否成功
     */
    boolean remove(Wrapper<Clerk> queryWrapper);

    /**
     * 批量保存店员
     *
     * @param entityList 店员集合
     * @return 是否成功
     */
    boolean saveBatch(Collection<Clerk> entityList);

    /**
     * 店员查询
     *
     * @param page
     * @param clerkQueryDTO
     * @return
     */
    IPage<ClerkVO> clerkForPage(PageVO page, ClerkQueryDTO clerkQueryDTO);

    /**
     * 管理端按店铺id查询店员分页
     *
     * @param page
     * @param clerkQueryDTO 查询参数，storeId 必填
     * @return
     */
    IPage<ClerkVO> clerkForPageByStore(PageVO page, ClerkQueryDTO clerkQueryDTO);

    /**
     * 查询店员详细
     *
     * @param id 店员id
     * @return
     */
    ClerkVO get(String id);

    /**
     * 修改店员信息
     *
     * @param clerkEditDTO 店员
     * @return
     */
    Clerk updateClerk(ClerkEditDTO clerkEditDTO);

    /**
     * 保存店员
     *
     * @param clerkAddDTO 店员
     * @return
     */
    Clerk saveClerk(ClerkAddDTO clerkAddDTO);

    /**
     * 根据客户id获取店员信息
     *
     * @param memberId 客户id
     * @return
     */
    Clerk getClerkByMemberId(String memberId);

    /**
     * 重置店员密码
     *
     * @param ids 店员ids
     */
    void resetPassword(List<String> ids);

    /**
     * 删除店员
     *
     * @param ids 店员ids
     */
    void deleteClerk(List<String> ids);

    /**
     * 检测客户有效性
     *
     * @param mobile 手机号码
     * @return
     */
    Member checkClerk(String mobile);

    /**
     * 店员状态操作
     *
     * @param id     店员id
     * @param status 状态
     */
    void disable(String id, Boolean status);


}
