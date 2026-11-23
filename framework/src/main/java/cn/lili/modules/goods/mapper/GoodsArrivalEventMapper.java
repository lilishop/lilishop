package cn.lili.modules.goods.mapper;

import cn.lili.modules.goods.entity.dos.GoodsArrivalEvent;
import com.baomidou.mybatisplus.core.mapper.BaseMapper;

/**
 * 主动补货持久事件映射器，沿用库存事务保存和回滚。
 * @author Bulbasaur
 * @since 2026-11-22
 */
public interface GoodsArrivalEventMapper extends BaseMapper<GoodsArrivalEvent> { }
