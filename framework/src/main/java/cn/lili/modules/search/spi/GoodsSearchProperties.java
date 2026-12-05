package cn.lili.modules.search.spi;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import org.springframework.boot.context.properties.ConfigurationProperties;
import org.springframework.stereotype.Component;

/**
 * 商品搜索引擎 SPI 选型配置属性。
 * 默认使用内置轻量级 {@code mysql} 引擎；引入外部搜索 Starter 后切换 {@code lili.search.engine} 即可生效。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Data
@Component
@ConfigurationProperties(prefix = "lili.search")
public class GoodsSearchProperties {

    @Schema(description = "当前启用的商品搜索引擎标识（不区分大小写），默认 mysql，可切换为外部 SPI 引擎如 meilisearch / elasticsearch")
    private String engine = "mysql";
}
