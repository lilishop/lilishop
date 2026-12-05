package cn.lili.common.vo;


import com.fasterxml.jackson.annotation.JsonInclude;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.io.Serializable;

/**
 * 前后端交互VO
 *
 * @author Chopper
 */
@Data
public class ResultMessage<T> implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * 成功标志
     */
    private boolean success;

    /**
     * 消息
     */
    private String message;

    /**
     * 返回代码
     */
    private Integer code;

    /**
     * 时间戳
     */
    private long timestamp = System.currentTimeMillis();

    @Schema(description = "请求链路追踪号，便于前后端与服务端日志对齐排障（仅存在追踪上下文时输出）")
    @JsonInclude(JsonInclude.Include.NON_NULL)
    private String traceId;

    /**
     * 结果对象
     */
    private T result;
}
