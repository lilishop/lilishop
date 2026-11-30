package cn.lili.modules.member.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.member.entity.dos.MemberGroup;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.service.IService;

/**
 * 客户分组业务接口。
 */
public interface MemberGroupService extends IService<MemberGroup> {

    /**
     * 按分组名称模糊分页查询客户分组。
     *
     * @param page      分页参数
     * @param groupName 分组名称关键词（可选）
     * @return 分组分页结果
     */
    IPage<MemberGroup> pageByName(PageVO page, String groupName);
}
