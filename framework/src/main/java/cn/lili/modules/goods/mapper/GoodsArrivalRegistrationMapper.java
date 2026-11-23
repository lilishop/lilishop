package cn.lili.modules.goods.mapper;

import cn.lili.modules.goods.entity.dos.GoodsArrivalRegistration;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import com.baomidou.mybatisplus.core.mapper.BaseMapper;
import org.apache.ibatis.annotations.Param;
import org.apache.ibatis.annotations.Select;

/**
 * 登记及任务持久化；SKU 行锁统一登记与主动补货的先后，登记行锁保护发送和取消。
 * @author Bulbasaur
 * @since 2026-11-22
 */
public interface GoodsArrivalRegistrationMapper extends BaseMapper<GoodsArrivalRegistration> {
    /**
     * 锁定 SKU 最新数据库行；只能在事务中调用。
     * @param id li_goods_sku.id
     * @return SKU 或空
     */
    @Select("SELECT * FROM li_goods_sku WHERE id = #{id} FOR UPDATE")
    GoodsSku lockSku(@Param("id") String id);

    /**
     * 锁定一轮登记以防止重复发送或越过取消。
     * @param id 登记ID
     * @return 登记或空
     */
    @Select("SELECT * FROM li_goods_arrival_registration WHERE id = #{id} FOR UPDATE")
    GoodsArrivalRegistration lockRegistration(@Param("id") String id);

    /**
     * 读取补货时已经提交的登记范围，调用方须持有同SKU锁，范围不依赖节点时钟或毫秒精度。
     * @param skuId 补货SKU ID
     * @return 最大登记序号，无登记为空；使用当前锁定读，避免库存批量查询已创建的旧事务快照漏登记
     */
    @Select("SELECT registration_sequence FROM li_goods_arrival_registration WHERE sku_id = #{skuId} ORDER BY registration_sequence DESC LIMIT 1 FOR UPDATE")
    Long registrationCutoff(@Param("skuId") String skuId);

    /**
     * 查询有界到期批次，终态任务不占据队头阻塞后续会员。
     * @param now 应用当前时间，避免依赖数据库会话的NOW时区
     * @return 最多100条待处理登记
     */
    @Select("""
        SELECT * FROM li_goods_arrival_registration
        WHERE status='PROCESSING' AND (
          expires_at <= #{now}
          OR (notice_status IN ('PENDING','RETRY') AND notice_next_at <= #{now})
        ) ORDER BY update_time, id LIMIT 100
        """)
    java.util.List<GoodsArrivalRegistration> selectDue(@Param("now") java.util.Date now);
}
