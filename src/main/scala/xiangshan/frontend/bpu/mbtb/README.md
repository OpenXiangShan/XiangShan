# MBTB 运行时 DSE（Constantin）配置

仿真时用 `--cst-file=FILE`（每行 `信号名 十进制值`）在启动时读取一次，运行中不变。`N`=hart id。

## 可调信号与范围

```
# set 数 log2（单位：log2）
mbtbNumSetsLog2_N : 4 ~ 8

# tag 位宽（单位：bit）
mbtbTagWidth_N : 8 ~ 16
```

物理 SRAM/Replacer 按 `MaxNumEntries` 定容、entry 的 tag 固定为 `MaxTagWidth` 位；动态值超范围会饱和到上限并由 `checkActiveConfig` 断言检查。

## 信号之间的关联关系

- `numSetsLog2` 决定有效 set 数 `2^numSetsLog2`：默认每 set 有 `NumWay*NumInternalBanks*NumAlignBanks=32` 项，`4~8` 对应 `512~8192` 项。
- `numSetsLog2` ↔ `tagWidth` 共同决定 set/tag 的地址窗口：set 取 `pc[base, base+numSetsLog2)`，tag 取其后 `tagWidth` 位；调小 set 会把被裁掉的高位折入 tag，调小 tag 会丢弃更高地址位（产生别名/更多误预测）。
- 物理约束 `base + MaxNumSetsLog2 + MaxTagWidth <= VAddrBits`。
- 所有值启动时读取一次，之后固定；多 hart 时每组信号带各自 `_N` 后缀。
