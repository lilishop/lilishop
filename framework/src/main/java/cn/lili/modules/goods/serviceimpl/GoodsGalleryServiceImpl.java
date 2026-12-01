package cn.lili.modules.goods.serviceimpl;

import cn.lili.modules.file.service.FileUrlService;
import cn.lili.modules.goods.entity.dos.GoodsGallery;
import cn.lili.modules.goods.mapper.GoodsGalleryMapper;
import cn.lili.modules.goods.service.GoodsGalleryService;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.List;

/**
 * 商品相册接口实现
 *
 * @author pikachu
 * @version v1.0
 * @since v1.0 2020-02-23 15:18:56
 */
@Service
@RequiredArgsConstructor
public class GoodsGalleryServiceImpl implements GoodsGalleryService {

    /** 商品相册数据访问 */
    private final GoodsGalleryMapper goodsGalleryMapper;

    /** 文件访问地址转换服务 */
    private final FileUrlService fileUrlService;

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void add(List<String> goodsGalleryList, String goodsId) {
        // 删除原来商品相册信息
        goodsGalleryMapper.delete(Wrappers.<GoodsGallery>lambdaQuery()
                .eq(GoodsGallery::getGoodsId, goodsId));
        // 确定好图片选择器后进行处理
        int i = 0;
        for (String origin : goodsGalleryList) {
            // 获取商品原图相册
            GoodsGallery galley = this.getGoodsGallery(origin);
            galley.setGoodsId(goodsId);
            // 默认第一个为默认图片
            galley.setIsDefault(i == 0 ? 1 : 0);
            i++;
            goodsGalleryMapper.insert(galley);
        }
    }

    @Override
    public GoodsGallery getGoodsGallery(String origin) {
        GoodsGallery goodsGallery = new GoodsGallery();
        // 各种展示尺寸统一使用原图，只转换公开访问地址。
        String imageUrl = fileUrlService.toPublicUrl(origin);
        goodsGallery.setSmall(imageUrl);
        goodsGallery.setThumbnail(imageUrl);
        goodsGallery.setOriginal(imageUrl);
        return goodsGallery;
    }

    @Override
    public List<GoodsGallery> goodsGalleryList(String goodsId) {
        // 根据商品id查询商品相册
        return goodsGalleryMapper.selectList(Wrappers.<GoodsGallery>lambdaQuery()
                .eq(GoodsGallery::getGoodsId, goodsId));
    }

    @Override
    public void removeByGoodsId(String goodsId) {
        goodsGalleryMapper.delete(Wrappers.<GoodsGallery>lambdaQuery()
                .eq(GoodsGallery::getGoodsId, goodsId));
    }

}
