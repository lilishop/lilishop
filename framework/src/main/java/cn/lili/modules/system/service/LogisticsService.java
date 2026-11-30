package cn.lili.modules.system.service;

import cn.lili.modules.order.order.entity.vo.OrderDetailVO;
import cn.lili.modules.system.entity.dos.Logistics;
import cn.lili.modules.system.entity.dto.LogisticsSetting;
import cn.lili.modules.system.entity.vo.Traces;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.List;
import java.util.Map;

/**
 * 物流公司业务层
 *
 * @author Chopper
 * @since 2020/11/17 8:02 下午
 */
public interface LogisticsService {

    /**
     * 根据 ID 查询物流公司
     *
     * @param id 物流公司 ID
     * @return 物流公司实体，不存在时返回 null
     */
    Logistics getById(String id);

    /**
     * 分页查询物流公司
     *
     * @param page 分页对象
     * @return 物流公司分页结果
     */
    IPage<Logistics> page(IPage<Logistics> page);

    /**
     * 新增物流公司
     *
     * @param logistics 物流公司实体
     * @return 是否保存成功
     */
    boolean save(Logistics logistics);

    /**
     * 根据 ID 更新物流公司
     *
     * @param logistics 物流公司实体
     * @return 是否更新成功
     */
    boolean updateById(Logistics logistics);

    /**
     * 根据 ID 删除物流公司
     *
     * @param id 物流公司 ID
     * @return 是否删除成功
     */
    boolean removeById(String id);

    /**
     * 查询物流信息
     *
     * @param logisticsId 物流公司ID
     * @param logisticsNo 单号
     * @param phone       手机号
     * @return 物流轨迹
     */
    Traces getLogisticTrack(String logisticsId, String logisticsNo, String phone);

    /**
     * 查询物流信息（带地图轨迹）
     *
     * @param logisticsId 物流公司ID
     * @param logisticsNo 单号
     * @param phone       手机号
     * @param from        出发地信息，最小颗粒到市级
     * @param to          目的地信息，最小颗粒到市级
     * @return 物流轨迹
     */
    Traces getLogisticMapTrack(String logisticsId, String logisticsNo, String phone, String from, String to);

    /**
     * 电子面单打印
     *
     * @param orderSn     订单编号
     * @param logisticsId 物流公司ID
     * @return 电子面单结果
     */
    Map labelOrder(String orderSn, String logisticsId);

    /**
     * 顺丰下单
     *
     * @param orderDetailVO 订单详情
     * @return 运单号
     */
    String sfCreateOrder(OrderDetailVO orderDetailVO);

    /**
     * 获取已开启的物流公司列表
     *
     * @return 物流公司列表
     */
    List<Logistics> getOpenLogistics();

    /**
     * 获取物流设置
     *
     * @return 物流设置
     */
    LogisticsSetting getLogisticsSetting();
}
