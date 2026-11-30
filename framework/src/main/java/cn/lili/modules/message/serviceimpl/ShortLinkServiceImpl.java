package cn.lili.modules.message.serviceimpl;

import cn.lili.modules.message.entity.dos.ShortLink;
import cn.lili.modules.message.mapper.ShortLinkMapper;
import cn.lili.modules.message.service.ShortLinkService;
import cn.lili.mybatis.util.PageUtil;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 短链接 业务实现
 *
 * @author Chopper
 */
@Service
@RequiredArgsConstructor
public class ShortLinkServiceImpl implements ShortLinkService {

    /** 短链接存储层 */
    private final ShortLinkMapper shortLinkMapper;

    @Override
    public ShortLink getById(String id) {
        return shortLinkMapper.selectById(id);
    }

    @Override
    public boolean save(ShortLink shortLink) {
        return shortLinkMapper.insert(shortLink) > 0;
    }

    @Override
    public List<ShortLink> queryShortLinks(ShortLink shortLink) {
        return shortLinkMapper.selectList(PageUtil.initWrapper(shortLink));
    }
}
