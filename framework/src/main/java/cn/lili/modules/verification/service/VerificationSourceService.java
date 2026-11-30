package cn.lili.modules.verification.service;

import cn.lili.cache.CachePrefix;
import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.SearchVO;
import cn.lili.modules.verification.entity.dos.VerificationSource;
import cn.lili.modules.verification.entity.dto.VerificationDTO;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.List;

/**
 * 验证码资源维护 业务层
 *
 * @author Chopper
 * @since 2020/11/17 3:44 下午
 */
public interface VerificationSourceService {

    /**
     * 缓存
     */
    String VERIFICATION_CACHE = CachePrefix.VERIFICATION.getPrefix();

    /**
     * 根据 ID 查询验证码资源
     *
     * @param id 资源 ID
     * @return 验证码资源，不存在时返回 null
     */
    VerificationSource getById(String id);

    /**
     * 保存验证码资源
     *
     * @param verificationSource 验证码资源实体
     * @return 是否保存成功
     */
    boolean save(VerificationSource verificationSource);

    /**
     * 根据 ID 更新验证码资源
     *
     * @param verificationSource 验证码资源实体
     * @return 是否更新成功
     */
    boolean updateById(VerificationSource verificationSource);

    /**
     * 根据 ID 列表批量删除验证码资源
     *
     * @param ids 资源 ID 列表
     * @return 是否删除成功
     */
    boolean removeByIds(List<String> ids);

    /**
     * 初始化缓存
     *
     * @return 验证码缓存对象
     */
    VerificationDTO initCache();

    /**
     * 获取验证缓存
     *
     * @return 验证码
     */
    VerificationDTO getVerificationCache();

    /**
     * 验证码资源分页查询
     *
     * @param entity   查询参数
     * @param searchVO 查询条件
     * @param pageVO   分页参数
     * @return 分页结果
     */
    IPage<VerificationSource> getByPage(VerificationSource entity, SearchVO searchVO, PageVO pageVO);
}
