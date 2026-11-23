package cn.lili.modules.goods.mapper;

import cn.lili.modules.goods.entity.dos.GoodsArrivalRestock;
import com.baomidou.mybatisplus.core.mapper.BaseMapper;

/**
 * 主动增加库存请求幂等凭据，主键为客户端生成并在网络重试时复用的请求ID。
 * @author Bulbasaur
 * @since 2026-11-22
 */
public interface GoodsArrivalRestockMapper extends BaseMapper<GoodsArrivalRestock> { }
