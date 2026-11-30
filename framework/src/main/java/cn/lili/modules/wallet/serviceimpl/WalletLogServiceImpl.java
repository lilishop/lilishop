package cn.lili.modules.wallet.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.order.trade.entity.vo.DepositQueryVO;
import cn.lili.modules.wallet.entity.dos.WalletLog;
import cn.lili.modules.wallet.mapper.WalletLogMapper;
import cn.lili.modules.wallet.service.WalletLogService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.Date;

/**
 * 预存款日志业务层实现
 *
 * @author pikachu
 * @since 2020-02-25 14:10:16
 */
@Service
@RequiredArgsConstructor
public class WalletLogServiceImpl implements WalletLogService {

    /** 预存款变动日志存储层 */
    private final WalletLogMapper walletLogMapper;

    @Override
    public boolean save(WalletLog walletLog) {
        return walletLogMapper.insert(walletLog) > 0;
    }

    @Override
    public IPage<WalletLog> depositLogPage(PageVO page, DepositQueryVO depositQueryVO) {
        //构建查询条件
        QueryWrapper<WalletLog> depositLogQueryWrapper = new QueryWrapper<>();
        //客户名称
        depositLogQueryWrapper.like(!CharSequenceUtil.isEmpty(depositQueryVO.getMemberName()), "member_name", depositQueryVO.getMemberName());
        //客户id
        depositLogQueryWrapper.eq(!CharSequenceUtil.isEmpty(depositQueryVO.getMemberId()), "member_id", depositQueryVO.getMemberId());
        //开始时间和结束时间
        if (!CharSequenceUtil.isEmpty(depositQueryVO.getStartDate()) && !CharSequenceUtil.isEmpty(depositQueryVO.getEndDate())) {
            Date start = cn.hutool.core.date.DateUtil.parse(depositQueryVO.getStartDate());
            Date end = cn.hutool.core.date.DateUtil.parse(depositQueryVO.getEndDate());
            depositLogQueryWrapper.between("create_time", start, end);
        }
        //查询返回数据
        return walletLogMapper.selectPage(PageUtil.initPage(page), depositLogQueryWrapper);
    }

    @Override
    public IPage<WalletLog> memberWalletLogPage(String memberId, PageVO pageVO) {
        return walletLogMapper.selectPage(PageUtil.initPage(pageVO),
                new QueryWrapper<WalletLog>().eq("member_id", memberId).orderByDesc("create_time"));
    }

    @Override
    public long countByQuery(LambdaQueryWrapper<WalletLog> wrapper) {
        Long count = walletLogMapper.selectCount(wrapper);
        return count == null ? 0L : count;
    }

    @Override
    public IPage<WalletLog> pageByQuery(Page<WalletLog> page, LambdaQueryWrapper<WalletLog> wrapper) {
        return walletLogMapper.selectPage(page, wrapper);
    }
}
