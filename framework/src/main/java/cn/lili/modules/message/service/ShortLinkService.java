package cn.lili.modules.message.service;

import cn.lili.modules.message.entity.dos.ShortLink;

import java.util.List;

/**
 * 短链接 业务层
 *
 * @author Chopper
 */
public interface ShortLinkService {

    /**
     * 根据 ID 查询短链接
     *
     * @param id 短链接 ID
     * @return 短链接，不存在时返回 null
     */
    ShortLink getById(String id);

    /**
     * 保存短链接
     *
     * @param shortLink 短链接实体
     * @return 是否保存成功
     */
    boolean save(ShortLink shortLink);

    /**
     * 根据模型，查询返回的集合
     *
     * @param shortLink 短链接模型
     * @return 端链接集合
     */
    List<ShortLink> queryShortLinks(ShortLink shortLink);
}
