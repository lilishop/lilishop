package cn.lili.modules.connect.service;

import cn.lili.cache.CachePrefix;
import cn.lili.common.security.token.Token;
import cn.lili.modules.connect.entity.Connect;
import cn.lili.modules.connect.entity.dto.ConnectAuthUser;
import cn.lili.modules.connect.entity.dto.WechatMPLoginParams;
import cn.lili.modules.member.entity.dto.ConnectQueryDTO;
import com.baomidou.mybatisplus.core.conditions.Wrapper;

import java.util.List;

/**
 * 联合登录接口
 *
 * @author Chopper
 */
public interface ConnectService {

    /**
     * 联合登录cookie 常量
     */
    String CONNECT_COOKIE = "CONNECT_COOKIE";
    /**
     * 联合登录cookie 常量
     */
    String CONNECT_TYPE = "CONNECT_TYPE";

    /**
     * 按条件查询单条联合登录记录
     *
     * @param queryWrapper 查询条件
     * @return 联合登录记录，不存在时返回 null
     */
    Connect getOne(Wrapper<Connect> queryWrapper);

    /**
     * 按条件查询单条联合登录记录
     *
     * @param queryWrapper 查询条件
     * @param throwEx      命中多条时是否抛出异常
     * @return 联合登录记录，不存在时返回 null
     */
    Connect getOne(Wrapper<Connect> queryWrapper, boolean throwEx);

    /**
     * 按条件查询联合登录记录列表
     *
     * @param queryWrapper 查询条件
     * @return 联合登录记录列表
     */
    List<Connect> list(Wrapper<Connect> queryWrapper);

    /**
     * 保存联合登录记录
     *
     * @param connect 联合登录实体
     * @return 是否保存成功
     */
    boolean save(Connect connect);

    /**
     * 根据 ID 更新联合登录记录
     *
     * @param connect 联合登录实体
     * @return 是否更新成功
     */
    boolean updateById(Connect connect);

    /**
     * 按条件删除联合登录记录
     *
     * @param queryWrapper 删除条件
     * @return 是否删除成功
     */
    boolean remove(Wrapper<Connect> queryWrapper);

    /**
     * 联合登录对象直接登录
     *
     * @param authUser 第三方登录返回封装类
     * @param uuid     用户uuid
     * @return token
     */
    Token unionLoginCallback(ConnectAuthUser authUser, String uuid);

    /**
     * 绑定
     *
     * @param unionId 第三方用户ID
     * @param type    绑定类型
     */
    void bind(String unionId, String type);

    /**
     * 解绑
     *
     * @param type 绑定类型
     */
    void unbind(String type);

    /**
     * 已绑定列表
     *
     * @return 已绑定类型列表
     */
    List<String> bindList();

    /**
     * 联合登录缓存key生成
     * 这个方法返回的key从缓存中可以获取到redis中记录到客户信息，有效时间30分钟
     *
     * @param type 联合登录类型
     * @param uuid 联合登录uuid
     * @return 返回KEY
     */
    static String cacheKey(String type, String uuid) {
        return CachePrefix.CONNECT_AUTH.getPrefix() + type + uuid;
    }

    /**
     * 微信一键登录
     * 小程序自动登录 没有账户自动注册
     *
     * @param params 微信小程序登录参数
     * @return token
     */
    Token miniProgramAutoLogin(WechatMPLoginParams params);

    /**
     * 根据查询dto获取查询对象
     *
     * @param connectQueryDTO 查询条件
     * @return 联合登录记录
     */
    Connect queryConnect(ConnectQueryDTO connectQueryDTO);

    /**
     * 根据客户id删除记录
     *
     * @param userId 客户id
     */
    void deleteByMemberId(String userId);

    /**
     * 绑定第三方平台用户
     *
     * @param userId  用户ID
     * @param unionId 第三方平台用户ID
     * @param type    平台类型
     */
    void loginBindUser(String userId, String unionId, String type);

    /**
     * 判断指定用户是否已绑定对应类型的联合登录账号
     *
     * @param userId    用户ID
     * @param unionType 联合登录类型
     * @return 是否已绑定
     */
    boolean isBound(String userId, String unionType);
}
