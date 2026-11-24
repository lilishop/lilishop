package cn.lili.modules.promotion.mapper;

import cn.lili.modules.promotion.entity.dos.LotteryClaim;
import com.baomidou.mybatisplus.core.mapper.BaseMapper;
import org.apache.ibatis.annotations.Param;
import org.apache.ibatis.annotations.Select;

/**
 * 商品领奖存储，主键行锁串行化地址提交、发货、确认收货及过期释放。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
public interface LotteryClaimMapper extends BaseMapper<LotteryClaim> {
    /**
     * 当前读并锁定未删除的领奖记录至调用事务结束。
     *
     * @param id 领奖记录ID
     * @return 当前记录，不存在时为null
     */
    @Select("SELECT * FROM li_lottery_claim WHERE id=#{id} AND delete_flag=0 FOR UPDATE")
    LotteryClaim lock(@Param("id") String id);
}
