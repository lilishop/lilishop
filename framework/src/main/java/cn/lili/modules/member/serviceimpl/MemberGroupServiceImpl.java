package cn.lili.modules.member.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.member.classification.ClassificationTaxonomyService;
import cn.lili.modules.member.entity.dos.MemberGroup;
import cn.lili.modules.member.mapper.MemberClassificationMapper;
import cn.lili.modules.member.mapper.MemberGroupMapper;
import cn.lili.modules.member.service.MemberGroupService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.service.impl.ServiceImpl;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.io.Serializable;

import static cn.lili.modules.member.classification.ClassificationRules.require;

/**
 * 客户分组业务实现，提供名称唯一校验、模糊分页及删除引用保护。
 */
@Service
public class MemberGroupServiceImpl extends ServiceImpl<MemberGroupMapper, MemberGroup> implements MemberGroupService {

    @Autowired
    private MemberClassificationMapper classificationMapper;

    /**
     * 按分组名称模糊分页查询客户分组。
     *
     * @param page      分页参数
     * @param groupName 分组名称关键词（可选）
     * @return 分组分页结果
     */
    @Override
    public IPage<MemberGroup> pageByName(PageVO page, String groupName) {
        LambdaQueryWrapper<MemberGroup> wrapper = new LambdaQueryWrapper<>();
        if (CharSequenceUtil.isNotBlank(groupName)) {
            wrapper.like(MemberGroup::getGroupName, groupName.trim());
        }
        return this.page(PageUtil.initPage(page), wrapper);
    }

    /**
     * 新增人工分组前规范名称并校验平台内未删除分组唯一性。
     *
     * @param entity 客户分组实体
     * @return 是否保存成功
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean save(MemberGroup entity) {
        require(entity != null, "分组信息不能为空");
        String normalizedName = ClassificationTaxonomyService.name(entity.getGroupName());
        entity.setGroupName(normalizedName);
        long duplicate = classificationMapper.count(
                "SELECT COUNT(*) FROM li_member_group WHERE delete_flag=0 AND group_name=?",
                normalizedName);
        require(duplicate == 0, "分组名称已存在");
        return super.save(entity);
    }

    /**
     * 修改人工分组前锁定记录、规范名称并校验除自身外的名称唯一性。
     *
     * @param entity 客户分组实体
     * @return 是否更新成功
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updateById(MemberGroup entity) {
        require(entity != null && CharSequenceUtil.isNotBlank(entity.getId()), "分组ID不能为空");
        require(classificationMapper.one("SELECT id FROM li_member_group WHERE id=? AND delete_flag=0 FOR UPDATE", entity.getId()) != null,
                "分组不存在");
        String normalizedName = ClassificationTaxonomyService.name(entity.getGroupName());
        entity.setGroupName(normalizedName);
        long duplicate = classificationMapper.count(
                "SELECT COUNT(*) FROM li_member_group WHERE delete_flag=0 AND group_name=? AND id<>?",
                normalizedName, entity.getId());
        require(duplicate == 0, "分组名称已存在");
        return super.updateById(entity);
    }

    /**
     * 删除人工分组前锁定分组并校验规则、客户和运营任务依赖，避免删除后静默扩大分群条件。
     *
     * @param id li_member_group 主键
     * @return 是否成功逻辑删除
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean removeById(Serializable id) {
        require(classificationMapper.one("SELECT id FROM li_member_group WHERE id=? AND delete_flag=0 FOR UPDATE", id) != null,
                "分组不存在");
        require(classificationMapper.count("SELECT COUNT(*) FROM li_member_group_user WHERE group_id=? AND delete_flag=0", id) == 0,
                "请先移除分组下客户");
        require(classificationMapper.count("SELECT COUNT(*) FROM li_member_segment WHERE delete_flag=0 AND JSON_SEARCH(rule_json,'one',?) IS NOT NULL", id.toString()) == 0,
                "分组被规则引用，请先修改分群");
        require(classificationMapper.count("SELECT COUNT(*) FROM li_member_operation_task WHERE status IN ('PENDING','RUNNING') AND JSON_SEARCH(target_ids,'one',?) IS NOT NULL", id.toString()) == 0,
                "分组存在运行中的运营任务");
        return super.removeById(id);
    }
}
