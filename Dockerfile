# ==============================================================================
# Lilishop 后端统一多阶段 Dockerfile（Java 21 / Spring Boot 4）
# 用途：通过 --build-arg MODULE=buyer-api|manager-api|im-api 构建任意后端服务镜像
# 示例：
#   docker build --build-arg MODULE=buyer-api   -t lilishop/buyer-api:latest .
#   docker build --build-arg MODULE=manager-api -t lilishop/manager-api:latest .
#   docker build --build-arg MODULE=im-api      -t lilishop/im-api:latest .
#
# 作者：Bulbasaur
# 创建日期：2026-12-06
# ==============================================================================

FROM maven:3.10.0-eclipse-temurin-27 AS builder

ARG MODULE=buyer-api
WORKDIR /build

# 校验构建目标模块，提前阻断非法参数
RUN case "${MODULE}" in \
      buyer-api|manager-api|im-api) ;; \
      *) echo "Unsupported MODULE: ${MODULE} (expected buyer-api, manager-api, or im-api)" >&2; exit 1 ;; \
    esac

# 先复制全部 Maven POM 文件以充分利用依赖层缓存
COPY pom.xml ./
COPY framework/pom.xml ./framework/
COPY plugins/pom.xml ./plugins/
COPY plugins/lilishop-plugin-oss-cloud/pom.xml ./plugins/lilishop-plugin-oss-cloud/
COPY buyer-api/pom.xml ./buyer-api/
COPY manager-api/pom.xml ./manager-api/
COPY im-api/pom.xml ./im-api/

RUN mvn -B -pl "${MODULE}" -am dependency:go-offline -DexcludeGroupIds=cn.lili || true

# 复制源码并编译目标模块及其依赖（framework / plugins）
COPY framework ./framework
COPY plugins ./plugins
COPY buyer-api ./buyer-api
COPY manager-api ./manager-api
COPY im-api ./im-api

# 筛选唯一的 Spring Boot 可执行 Fat JAR（排除 sources / javadoc / tests / plain / original）
RUN mvn -B -pl "${MODULE}" -am package -DskipTests \
    && JAR_PATH="$(find "${MODULE}/target" -maxdepth 1 -type f -name "${MODULE}-*.jar" \
         ! -name "*-sources.jar" ! -name "*-javadoc.jar" ! -name "*-tests.jar" ! -name "*-plain.jar" \
         | head -n 1)" \
    && test -n "${JAR_PATH}" \
    && cp "${JAR_PATH}" /build/app.jar \
    && case "${MODULE}" in \
         buyer-api) echo 8888 ;; \
         manager-api) echo 8887 ;; \
         im-api) echo 8885 ;; \
       esac > /build/default-port

FROM eclipse-temurin:21-jre-alpine AS runtime

ARG MODULE=buyer-api
LABEL org.opencontainers.image.title="lilishop-${MODULE}" \
      org.opencontainers.image.licenses="Apache-2.0"

RUN apk add --no-cache tzdata wget \
    && cp /usr/share/zoneinfo/Asia/Shanghai /etc/localtime \
    && echo "Asia/Shanghai" > /etc/timezone \
    && addgroup -g 1000 -S lilishop \
    && adduser -u 1000 -S -G lilishop lilishop \
    && mkdir -p /app/data/uploads /app/logs \
    && chown -R lilishop:lilishop /app

WORKDIR /app

COPY --from=builder --chown=lilishop:lilishop /build/app.jar /app/app.jar
COPY --from=builder --chown=lilishop:lilishop /build/default-port /app/default-port

USER lilishop

ENV TZ=Asia/Shanghai \
    JAVA_OPTS="-XX:+UseContainerSupport -XX:MaxRAMPercentage=75.0"

EXPOSE 8888 8887 8885

# 三端均已集成 Actuator 并匿名放行 /actuator/health；端口优先跟随 SERVER_PORT 环境变量，未指定则读模块默认端口
HEALTHCHECK --interval=15s --timeout=5s --start-period=60s --retries=5 \
  CMD sh -c 'PORT="${SERVER_PORT:-$(cat /app/default-port)}"; wget -q -T 3 -O /dev/null "http://127.0.0.1:${PORT}/actuator/health"'

# 使用 exec 让 Java 成为 PID 1，确保 SIGTERM 触发 Spring Boot graceful shutdown
ENTRYPOINT ["sh", "-c", "exec java ${JAVA_OPTS} -Djava.security.egd=file:/dev/./urandom -jar /app/app.jar \"$@\"", "--"]
