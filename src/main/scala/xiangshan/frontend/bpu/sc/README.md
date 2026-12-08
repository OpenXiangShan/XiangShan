# SC 运行时 DSE（Constantin）配置

仿真时用 `--cst-file=FILE`（每行 `信号名 十进制值`）在启动时读取一次，运行中不变。`N`=hart id，`i`=表下标（默认 path/global/bw 各 2 张，imli/bias 各 1 张）。

## 可调信号与范围

```
# set 数 log2（单位：log2）
scPathTableNumSetsLog2_N_i : 4 ~ 8
scGlobalTableNumSetsLog2_N_i : 4 ~ 8
scBwTableNumSetsLog2_N_i : 4 ~ 8
scImliTableNumSetsLog2_N : 4 ~ 8
scBiasTableNumSetsLog2_N : 4 ~ 8

# 历史长度
scPathTableHistLen_N_i : {4, 6, 8, 16, 24}   # 离散候选集
scGlobalTableHistLen_N_i : 0 ~ 16
scBwTableHistLen_N_i : 0 ~ 8
scImliTableHistLen_N : 0 ~ 8
# bias 表历史长度固定为 0，不可调

# 全局计数器 / 阈值
scCtrWidth_N : 3 ~ 8            # 标称 2~8，但 2 无可选阈值，实际有效 3~8
scThresholdInit_N : 832 ~ 128*(2^scCtrWidth - 1)
```

`scThresholdInit` 按位宽：`W=3:[832,896]`，`4:[832,1920]`，`5:[832,3968]`，`6:[832,8064]`，`7:[832,16256]`，`8:[832,32640]`。

## 信号之间的关联关系

- `scCtrWidth` ↔ `scThresholdInit`：阈值上限 = `128*(2^ctrWidth-1)`，改位宽要同步改阈值初值；默认 `1130` 在 `W=3` 时超上限，需降到 `≤896`。
- `numSetsLog2` ↔ 历史长度共同决定 set 索引：path 表折叠深度 = `min(histLen, numSetsLog2)`，且 `histLen` 只能取 `{4,6,8,16,24}`；global/bw/imli 可各自独立在范围内取值。
- 所有值在启动时读取一次，之后固定。
- 多 hart 时每组信号带各自 `_N` 后缀，需分别设置。
