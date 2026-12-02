package cn.lili.modules.member.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.member.entity.dos.MemberAddress;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.io.Serializable;

/**
 * 收货地址业务层
 *
 * @author Chopper
 * @since 2020/11/18 9:45 上午
 */
public interface MemberAddressService {

    /**
     * 根据主键查询收货地址
     *
     * @param id 主键
     * @return 收货地址
     */
    MemberAddress getById(Serializable id);

    /**
     * 根据客户获取客户地址分页列表
     *
     * @param page     分页条件
     * @param memberId 客户ID
     * @return 客户地址分页列表
     */
    IPage<MemberAddress> getAddressByMember(PageVO page, String memberId);

    /**
     * 根据地址ID获取当前客户地址信息
     *
     * @param id 地址ID
     * @return 当前客户的地址信息
     */
    MemberAddress getMemberAddress(String id);

    /**
     * 根据地址ID获取当前客户地址信息
     *
     * @return 当前客户的地址信息
     */
    MemberAddress getDefaultMemberAddress();

    /**
     * 添加客户收货地址
     *
     * @param memberAddress 收货地址
     * @return 操作状态
     */
    MemberAddress saveMemberAddress(MemberAddress memberAddress);

    /**
     * 修改客户收货地址信息
     *
     * @param memberAddress 收货地址
     * @return 操作状态
     */
    MemberAddress updateMemberAddress(MemberAddress memberAddress);

    /**
     * 删除客户收货地址信息
     *
     * @param id 收货地址ID
     * @return 操作状态
     */
    boolean removeMemberAddress(String id);

}