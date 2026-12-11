package cn.lili.controller.order;

import cn.lili.controller.manager.order.OrderManagerController;
import cn.lili.controller.seller.order.OrderStoreController;
import org.junit.jupiter.api.Test;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;

import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.put;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * 订单改价接口下线回归测试，确保旧管理端及商家端请求无法再通过路由修改金额。
 *
 * @author Bulbasaur
 * @since 2026-11-18
 */
class OrderPriceEndpointRemovalTest {

    /**
     * 验证管理端旧改价路径已移除，即使携带有效金额也无法访问。
     *
     * @throws Exception 模拟请求执行失败
     */
    @Test
    void managerPriceEndpointIsUnavailable() throws Exception {
        MockMvcBuilders.standaloneSetup(new OrderManagerController(null, null, null)).build()
                .perform(put("/manager/order/order/update/SN-2001/price").param("price", "0.01"))
                .andExpect(status().isNotFound());
    }

    /**
     * 验证商家端旧改价路径已移除，防止旧客户端继续提交改价请求。
     *
     * @throws Exception 模拟请求执行失败
     */
    @Test
    void sellerPriceEndpointIsUnavailable() throws Exception {
        MockMvcBuilders.standaloneSetup(new OrderStoreController(null, null, null, null, null)).build()
                .perform(put("/store/order/order/update/SN-2001/price").param("orderPrice", "0.01"))
                .andExpect(status().isNotFound());
    }
}
