package cn.lili.controller.message;

import cn.hutool.json.JSONUtil;
import cn.lili.common.enums.ResultUtil;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.connect.entity.enums.SourceEnum;
import cn.lili.modules.connect.service.ConnectService;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.WechatOfficialAccountSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.entity.vo.WechatOfficialAccountSettingVO;
import cn.lili.modules.system.service.SettingService;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

/**
 * 买家端,公众号通知接口
 *
 * @author Bulbasaur
 * @since 2026-11-02
 */
@RestController
@Tag(name = "买家端,公众号通知接口")
@RequestMapping("/buyer/message/wechatOfficialAccount")
@RequiredArgsConstructor
public class WechatOfficialAccountBuyerController {

    /** 系统配置服务 */
    private final SettingService settingService;
    /** 第三方联合登录绑定服务 */
    private final ConnectService connectService;

    @Operation(summary = "获取公众号通知配置及当前会员绑定状态")
    @GetMapping
    public ResultMessage<WechatOfficialAccountSettingVO> get() {
        WechatOfficialAccountSettingVO vo = new WechatOfficialAccountSettingVO();
        Setting setting = settingService.get(SettingEnum.WECHAT_OFFICIAL_ACCOUNT_SETTING.name());
        WechatOfficialAccountSetting oaSetting = setting == null || setting.getSettingValue() == null
                ? new WechatOfficialAccountSetting()
                : JSONUtil.toBean(setting.getSettingValue(), WechatOfficialAccountSetting.class);

        boolean enabled = Boolean.TRUE.equals(oaSetting.getEnabled()) && oaSetting.getArticleUrl() != null;
        vo.setEnabled(enabled);
        vo.setAccountName(oaSetting.getAccountName());
        vo.setArticleUrl(enabled ? oaSetting.getArticleUrl() : null);

        AuthUser authUser = UserContext.getCurrentUser();
        boolean bound = authUser != null
                && connectService.isBound(authUser.getId(), SourceEnum.WECHAT_OFFIACCOUNT_OPEN_ID.name());
        vo.setBound(bound);
        return ResultUtil.data(vo);
    }
}
