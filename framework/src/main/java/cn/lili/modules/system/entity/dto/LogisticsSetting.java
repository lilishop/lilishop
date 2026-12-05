package cn.lili.modules.system.entity.dto;

import cn.lili.modules.logistics.entity.enums.LogisticsEnum;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.io.Serializable;
import java.util.Map;

/**
 * 快递设置
 *
 * @author Chopper
 * @since 2020-03-10 10:04 上午
 */
@Data
public class LogisticsSetting implements Serializable {
    private static final long serialVersionUID = 3520379500723173689L;

    /**
     * 快递查询类型
     *
     * @see LogisticsEnum
     */
    private String type;

    /**
     * 企业id
     */
    private String kdniaoEbusinessID;
    /**
     * 密钥
     */
    private String kdniaoAppKey;

    /**
     * 调用端口
     */
    private String requestType;

    /**
     * 快递100 授权码，请申请企业版获取
     */
    private String kuaidi100Customer;
    /**
     * 快递100 Key
     */
    private String kuaidi100Key;

    /**
     * 顺丰顾客编码
     */
    String clientCode;

    /**
     * 顺丰校验码
     */
    String checkWord;

    /**
     * 顺丰请求地址
     */
    String callUrl;

    /**
     * 顺丰打印模板
     */
    String templateCode;

    /**
     * 顺丰月结号
     */
    String monthlyCardNo;

    @Schema(description = "扩展插件自定义配置键值对，供第三方 SPI 物流插件透传参数而无需修改核心配置类")
    private Map<String, Object> extra;
}
