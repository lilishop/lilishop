package cn.lili.timetask.handler.impl.store;

import cn.lili.common.enums.SwitchEnum;
import cn.lili.modules.member.entity.vo.StoreRatingVO;
import cn.lili.modules.member.service.MemberEvaluationService;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.store.service.StoreService;
import cn.lili.timetask.handler.EveryDayExecute;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;

import java.util.List;

/**
 * 店铺评分
 *
 * @author Chopper
 * @since 2021/3/15 5:30 下午
 */
@Component
@RequiredArgsConstructor
public class StoreRatingExecute implements EveryDayExecute {

    /** 店铺服务 */
    private final StoreService storeService;
    /** 客户评价服务 */
    private final MemberEvaluationService memberEvaluationService;

    @Override
    public void execute() {
        //获取所有开启的店铺
        List<Store> storeList = storeService.listOpenStores();
        for (Store store : storeList) {
            //店铺所有开启的评价
            StoreRatingVO storeRatingVO = memberEvaluationService.getStoreRatingVO(store.getId(), SwitchEnum.OPEN.name());

            if (storeRatingVO != null) {
                //保存评分
                storeService.updateStoreRating(store.getId(),
                        storeRatingVO.getDescriptionScore(),
                        storeRatingVO.getDeliveryScore(),
                        storeRatingVO.getServiceScore());
            }
        }
    }
}
