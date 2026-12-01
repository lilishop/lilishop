package cn.lili.modules.store.service;

import cn.hutool.core.date.DateTime;
import cn.lili.modules.store.entity.dos.Bill;
import cn.lili.modules.store.entity.dto.BillSearchParams;
import cn.lili.modules.store.entity.vos.BillListVO;
import com.baomidou.mybatisplus.core.metadata.IPage;
import jakarta.servlet.http.HttpServletResponse;
import org.springframework.cache.annotation.CacheConfig;

import java.util.Date;

/**
 * 结算单业务层
 *
 * @author Chopper
 * @since 2020/11/17 4:28 下午
 */
@CacheConfig(cacheNames = "bill")
public interface BillService {

    /**
     * 按主键查询结算单
     *
     * @param id 结算单 ID
     * @return 结算单
     */
    Bill getById(String id);

    /**
     * 按店铺 ID 同步更新结算单中的店铺名称
     *
     * @param storeId   店铺 ID
     * @param storeName 店铺名称
     * @return 是否更新成功
     */
    boolean updateStoreName(String storeId, String storeName);

    /**
     * 生成结算单
     *
     * @param storeId   商家ID
     * @param startTime 开始时间
     * @param endTime   结束时间
     */
    void createBill(String storeId, Date startTime, DateTime endTime);

    /**
     * 立即结算
     * 用于关闭商家，立即结算使用
     *
     * @param storeId 店铺 ID
     * @param endTime 结束时间
     */
    void immediatelyBill(String storeId, Long endTime);

    /**
     * 获取结算单分页
     *
     * @param billSearchParams 结算单搜索条件
     * @return 结算单分页
     */
    IPage<BillListVO> billPage(BillSearchParams billSearchParams);

    /**
     * 商家核对结算单
     *
     * @param id 结算单ID
     * @return 操作状态
     */
    boolean check(String id);

    /**
     * 平台结算
     *
     * @param id 结算单ID
     * @return 操作状态
     */
    boolean complete(String id);

    /**
     * 下载结算单 Excel（委托财务导出服务统一导出）
     *
     * @param response HTTP 响应
     * @param id       结算单ID
     */
    void download(HttpServletResponse response, String id);
}