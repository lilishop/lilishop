package cn.lili.modules.system.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.system.entity.dos.AppVersion;
import com.baomidou.mybatisplus.core.metadata.IPage;

/**
 * APP版本控制业务层
 *
 * @author Chopper
 * @since 2020/11/17 8:02 下午
 */
public interface AppVersionService {

    /**
     * 新增 APP 版本记录
     *
     * @param appVersion 版本实体
     * @return 是否保存成功
     */
    boolean save(AppVersion appVersion);

    /**
     * 根据 ID 更新 APP 版本记录
     *
     * @param appVersion 版本实体
     * @return 是否更新成功
     */
    boolean updateById(AppVersion appVersion);

    /**
     * 根据 ID 删除 APP 版本记录
     *
     * @param id 版本 ID
     * @return 是否删除成功
     */
    boolean removeById(String id);

    /**
     * 获取最新版本号
     *
     * @param appType app类型
     * @return APP版本信息
     */
    AppVersion getAppVersion(String appType);

    /**
     * 检测版本是否存在
     *
     * @param appVersion 版本信息
     * @return 校验是否通过
     */
    boolean checkAppVersion(AppVersion appVersion);

    /**
     * 按应用类型分页查询版本列表（按创建时间倒序）
     *
     * @param type   应用类型（可为空，为空时查询全部）
     * @param pageVO 分页参数
     * @return 版本分页列表
     */
    IPage<AppVersion> pageByType(String type, PageVO pageVO);
}
