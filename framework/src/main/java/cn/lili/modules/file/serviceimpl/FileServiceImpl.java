package cn.lili.modules.file.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.modules.file.entity.File;
import cn.lili.modules.file.entity.dto.FileOwnerDTO;
import cn.lili.modules.file.entity.enums.FileCategoryEnum;
import cn.lili.modules.file.mapper.FileMapper;
import cn.lili.modules.file.plugin.FilePluginFactory;
import cn.lili.modules.file.service.FileService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.ArrayList;
import java.util.List;

/**
 * 文件管理业务层实现
 *
 * @author Chopper
 * @since 2020/11/26 17:50
 */
@Service
@RequiredArgsConstructor
public class FileServiceImpl implements FileService {

    /** 文件存储层 */
    private final FileMapper fileMapper;
    /** 文件存储插件工厂 */
    private final FilePluginFactory filePluginFactory;

    @Override
    public boolean save(File file) {
        return fileMapper.insert(file) > 0;
    }

    @Override
    public File getById(String id) {
        return fileMapper.selectById(id);
    }

    @Override
    public boolean updateById(File file) {
        return fileMapper.updateById(file) > 0;
    }

    @Override
    public void batchDelete(List<String> ids) {
        LambdaQueryWrapper<File> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.in(File::getId, ids);

        List<File> files = fileMapper.selectList(queryWrapper);
        List<String> keys = new ArrayList<>();
        files.forEach(item -> keys.add(item.getFileKey()));
        if (!keys.isEmpty()) {
            filePluginFactory.filePlugin().deleteFile(keys);
        }
        fileMapper.delete(queryWrapper);
    }

    @Override
    public void batchDeleteByDirectory(String directoryId) {
        LambdaQueryWrapper<File> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.eq(File::getFileDirectoryId, directoryId);

        List<File> files = fileMapper.selectList(queryWrapper);
        List<String> keys = new ArrayList<>();
        files.forEach(item -> keys.add(item.getFileKey()));
        if (!keys.isEmpty()) {
            filePluginFactory.filePlugin().deleteFile(keys);
        }
        fileMapper.delete(queryWrapper);
    }

    @Override
    public Boolean countByDirectory(String directoryId) {
        Long count = fileMapper.selectCount(new LambdaQueryWrapper<File>().eq(File::getFileDirectoryId, directoryId));
        return count != null && count > 0;
    }

    @Override
    public void batchDelete(List<String> ids, AuthUser authUser) {
        LambdaQueryWrapper<File> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.in(File::getId, ids);

        queryWrapper.eq(File::getUserEnums, authUser.getRole().name());
        //操作图片属性判定
        switch (authUser.getRole()) {
            case MEMBER:
                queryWrapper.eq(File::getOwnerId, authUser.getId());
                break;
            case STORE:
                queryWrapper.eq(File::getOwnerId, authUser.getStoreId());
                break;
            case MANAGER:
                break;
            default:
                throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
        }
        List<File> files = fileMapper.selectList(queryWrapper);
        List<String> keys = new ArrayList<>();
        files.forEach(item -> keys.add(item.getFileKey()));
        filePluginFactory.filePlugin().deleteFile(keys);
        fileMapper.delete(queryWrapper);
    }

    @Override
    public IPage<File> customerPage(FileOwnerDTO fileOwnerDTO) {
        LambdaQueryWrapper<File> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.like(CharSequenceUtil.isNotEmpty(fileOwnerDTO.getName()), File::getName, fileOwnerDTO.getName())
            .like(CharSequenceUtil.isNotEmpty(fileOwnerDTO.getOwnerName()), File::getOwnerName,
                fileOwnerDTO.getOwnerName())
            .eq(CharSequenceUtil.isNotEmpty(fileOwnerDTO.getUserEnums()), File::getUserEnums,
                fileOwnerDTO.getUserEnums())
            .eq(CharSequenceUtil.isNotEmpty(fileOwnerDTO.getFileDirectoryId()), File::getFileDirectoryId,
                fileOwnerDTO.getFileDirectoryId())
            .like(CharSequenceUtil.isNotEmpty(fileOwnerDTO.getFileKey()), File::getFileKey, fileOwnerDTO.getFileKey());
        applyCategoryFilter(queryWrapper, fileOwnerDTO);
        queryWrapper.between(
                CharSequenceUtil.isNotEmpty(fileOwnerDTO.getStartDate()) && CharSequenceUtil.isNotEmpty(
                    fileOwnerDTO.getEndDate()), File::getCreateTime, fileOwnerDTO.getStartDate(),
                fileOwnerDTO.getEndDate());
        return fileMapper.selectPage(PageUtil.initPage(fileOwnerDTO), queryWrapper);
    }

    @Override
    public IPage<File> customerPageOwner(FileOwnerDTO fileOwnerDTO) {
        LambdaQueryWrapper<File> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.eq(CharSequenceUtil.isNotEmpty(fileOwnerDTO.getOwnerId()), File::getOwnerId,
                fileOwnerDTO.getOwnerId()).eq(File::getUserEnums, fileOwnerDTO.getUserEnums())
            .eq(CharSequenceUtil.isNotEmpty(fileOwnerDTO.getFileDirectoryId()), File::getFileDirectoryId,
                fileOwnerDTO.getFileDirectoryId())
            .like(CharSequenceUtil.isNotEmpty(fileOwnerDTO.getName()), File::getName, fileOwnerDTO.getName())
            .like(CharSequenceUtil.isNotEmpty(fileOwnerDTO.getFileKey()), File::getFileKey, fileOwnerDTO.getFileKey());
        applyCategoryFilter(queryWrapper, fileOwnerDTO);
        queryWrapper.between(
                CharSequenceUtil.isNotEmpty(fileOwnerDTO.getStartDate()) && CharSequenceUtil.isNotEmpty(
                    fileOwnerDTO.getEndDate()), File::getCreateTime, fileOwnerDTO.getStartDate(),
                fileOwnerDTO.getEndDate());
        return fileMapper.selectPage(PageUtil.initPage(fileOwnerDTO), queryWrapper);
    }

    /**
     * 按文件分类筛选，兼容旧版 fileType=image/video 参数
     */
    private void applyCategoryFilter(LambdaQueryWrapper<File> queryWrapper, FileOwnerDTO fileOwnerDTO) {
        if (CharSequenceUtil.isNotEmpty(fileOwnerDTO.getFileCategory())) {
            queryWrapper.eq(File::getFileCategory, fileOwnerDTO.getFileCategory());
            return;
        }
        FileCategoryEnum legacyCategory = FileCategoryEnum.fromLegacyFileType(fileOwnerDTO.getFileType());
        if (legacyCategory != null) {
            queryWrapper.eq(File::getFileCategory, legacyCategory.name());
            return;
        }
        queryWrapper.like(CharSequenceUtil.isNotEmpty(fileOwnerDTO.getFileType()), File::getFileType,
            fileOwnerDTO.getFileType());
    }
}
