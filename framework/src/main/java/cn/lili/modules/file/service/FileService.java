package cn.lili.modules.file.service;

import cn.lili.common.security.AuthUser;
import cn.lili.modules.file.entity.File;
import cn.lili.modules.file.entity.dto.FileOwnerDTO;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.List;

/**
 * 文件管理业务层
 *
 * @author Chopper
 */
public interface FileService {

    /**
     * 保存文件记录
     *
     * @param file 文件实体
     * @return 是否保存成功
     */
    boolean save(File file);

    /**
     * 根据 ID 查询文件记录
     *
     * @param id 文件 ID
     * @return 文件实体，不存在时返回 null
     */
    File getById(String id);

    /**
     * 根据 ID 更新文件记录
     *
     * @param file 文件实体
     * @return 是否更新成功
     */
    boolean updateById(File file);

    /**
     * 批量删除
     *
     * @param ids 文件 ID 列表
     */
    void batchDelete(List<String> ids);

    /**
     * 根据文件夹ID批量删除
     *
     * @param directoryId 文件夹ID
     */
    void batchDeleteByDirectory(String directoryId);

    /**
     * 根据文件夹ID查看是否有文件
     *
     * @param directoryId 文件夹ID
     * @return 是否存在文件
     */
    Boolean countByDirectory(String directoryId);

    /**
     * 所有者批量删除
     *
     * @param ids      ID
     * @param authUser 操作者
     */
    void batchDelete(List<String> ids, AuthUser authUser);

    /**
     * 自定义搜索分页
     *
     * @param fileOwnerDTO 文件查询
     * @return 文件分页列表
     */
    IPage<File> customerPage(FileOwnerDTO fileOwnerDTO);

    /**
     * 所属文件数据查询
     *
     * @param ownerDTO 文件查询
     * @return 文件分页列表
     */
    IPage<File> customerPageOwner(FileOwnerDTO ownerDTO);

}
