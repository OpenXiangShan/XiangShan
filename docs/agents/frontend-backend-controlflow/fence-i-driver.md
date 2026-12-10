# Fence.i Backend Driver 设计

状态：`PROPOSED`
范围：Frontend BT 验证环境中的 `fence.i + backend redirect + redirectFlush` 协议激励
目标：directed/random 用例不再直接写 `clock_reset.io_fencei.value`

## 结论

fence.i 应建模为 backend 控制流事务，由现有 `BackendModel` 调度，并由现有 `BackendAgent` 同时驱动：

```text
clock_reset.io_fencei
backend_to_ftq.redirect_valid
backend_to_ftq.redirect_bits_*
```

不建议把这一协议放入 `ICacheAgent`。`ICacheAgent` 负责 L2 A/D 延迟、corrupt 和 denied 响应，不负责后端控制流。

也不建议让每个用例继续手写：

```python
env.clock_reset.io_fencei.value = 1
env.step(1)
env.clock_reset.io_fencei.value = 0
env.backend_model.inject_redirect(...)
```

这会把同一架构协议复制到多个用例中，并允许产生孤立的 fencei 或遗漏 redirect 的不合法状态。

## 现有环境中的职责

```text
BackendModel
  决定何时提交、resolve 或 redirect

BackendAgent
  把 BackendModel 的事务转换为 DUT 顶层输入

FrontendEnv
  协调 model、agent、monitor 的 cycle 顺序

ICacheAgent
  L2 A/D 响应行为
```

现有 `BackendCycleActions` 已有 `redirect_payload`。新增 fence.i 事务应扩展现有后端动作，不建立第二套控制流调度器。

## 推荐接口

`FrontendEnv` 暴露单一高层入口：

```python
txn = env.issue_fence_i(
    target_pc=0x8000005e,
    ftq_idx=(0, 24),
    level=1,
    redirect_delay=0,
    timeout_cycles=64,
)
env.wait_fence_i(txn, max_cycles=128)
```

也可以拆成显式入队和等待：

```python
txn = env.backend_model.queue_fence_i(
    transaction_id="fence-i-001",
    target_pc=0x8000005e,
    source_ftq_flag=0,
    source_ftq_value=24,
    redirect_level=1,
    delay_cycles=0,
)
env.wait_fence_i(txn, max_cycles=128)
```

用例只描述：

```text
在什么 FTQ/PC 上下文执行 fence.i
下一 PC target 是什么
允许的最长响应窗口
```

不应再公开或直接使用原始 fencei 写入作为常规测试 API。

## 数据结构

建议在 `env/model/backend_runtime.py` 增加不可变 action 或 transaction：

```python
@dataclass(frozen=True)
class FenceITransaction:
    transaction_id: str
    target_pc: int
    source_ftq_flag: int | None
    source_ftq_value: int | None
    source_ftq_offset: int | None
    redirect_level: int
    redirect_class: BackendRedirectClass
    fencei_assert_cycle: int
    redirect_cycle: int
    timeout_cycle: int
```

`BackendCycleActions` 可增加：

```python
fence_i: Optional[FenceITransaction] = None
```

`FenceITransaction` 是逻辑事务。周期到 `fencei_assert_cycle` 时，`BackendAgent` 在同一个 driver 路径中生成该事务的 fencei pulse 和 redirect payload。

## BackendAgent 修改

### Bind

扩展 `BackendAgent.bind()`：

```python
backend_agent.bind(
    to_ftq_if=env.backend_to_ftq_if,
    to_ibuf_if=env.backend_to_ibuf_if,
    status_if=env.backend_status_if,
    wfi_if=env.backend_wfi_if,
    fencei_signal=env.clock_reset.io_fencei,
)
```

### One-shot 清理

`BackendAgent.start_cycle()` 每次清理上一次的 one-shot 信号：

```text
redirect_valid
resolve_valid
ftq_idx_ahead_valid
fencei
```

避免 fencei 或 redirect 意外跨周期保持。

### 原子驱动

新增：

```python
def drive_fence_i(self, transaction, redirect_payload):
    self.drive_redirect(redirect_payload)
    self._write(self._fencei_signal, 1)
```

fencei pulse 的持续周期数由协议 profile 决定。`Frontend.scala` 当前使用：

```scala
icache.io.fencei := RegNext(io.fencei)
```

因此 driver 必须记录顶层 assertion cycle 和 ICache 侧观测 cycle，不能假设两侧无条件同拍。

## BackendModel 修改

### 新事务队列

在现有 pending event/redirect 调度机制中增加 fence.i 事务。它必须和 redirect 绑定为同一 transaction ID，不能成为两个独立可丢失的 action。

### 调度阶段

```text
QUEUED
  -> REDIRECT_READY
  -> FENCEI_READY
  -> WAIT_FLUSH
  -> COMPLETE
```

具体发布顺序和允许时序由架构协议确定。默认应生成一个完整的 fence.i 事务：

```text
source FTQ/PC
target PC
redirect level
fencei pulse
redirectFlush
```

### 互斥

以下事件需要明确仲裁，不允许静默覆盖：

- 同一周期已有其他 backend redirect
- 已有未完成 fence.i transaction
- satp/trap exception redirect
- BPU flush redirect
- backend reset

若不能组合，driver 应等待或明确报错。若可以组合，必须记录 combination 和优先级。

## FrontendEnv 修改

在 `_create_collaborators()` 中继续使用现有 `backend_model` 和 `backend_agent`。

在 `_bind_collaborators()` 中把 `clock_reset.io_fencei` 绑定给 `BackendAgent`。

在 `_drive_backend_cycle()` 中，当 `actions.fence_i` 存在时调用原子的 fence.i 驱动方法。不要从 directed test 直接驱动这段信号序列。

建议由 `FrontendEnv` 仅提供高层便利方法，内部始终委托给 BackendModel/Agent。

## Protocol Checker

建议新增：

```text
src/test/python/Frontend/env/checkers/fence_i_protocol_checker.py
```

Checker 绑定：

```text
clock_reset.io_fencei
backend_to_ftq.redirect
FrontendMonitor 的 redirect 观察
FTQ redirect / redirectFlush
ICache MissUnit fencei
MainPipe flush
```

检查项：

1. 每个 fencei pulse 都属于已登记的 transaction。
2. 每个 fencei transaction 都必须在规定窗口内出现 backend redirect。
3. redirect target、source FTQ 和 transaction ID 必须一致。
4. FTQ/ICache 必须观测到对应 redirectFlush。
5. 不允许孤立 fencei。
6. 不允许 fence transaction 超时后静默完成。
7. 不允许两个 fencei transaction 无说明地重叠。
8. 失败时输出完整 event trace。

## 测试 API 迁移

### 当前做法

```python
env.clock_reset.io_fencei.value = 1
env.step(1)
env.clock_reset.io_fencei.value = 0
```

### 目标做法

```python
txn = env.issue_fence_i(
    target_pc=next_pc,
    ftq_idx=(0, 24),
    level=1,
)
env.wait_fence_i(txn)
```

用例不再了解 fencei 经过 `RegNext` 的具体实现，也不再自行拼装 redirect payload。

## 落地顺序

1. 增加 `FenceITransaction` 和 `BackendCycleActions.fence_i`。
2. 扩展 `BackendAgent`，绑定 fencei 并支持原子驱动。
3. 在 `BackendModel` 增加事务队列和状态机。
4. 在 `FrontendEnv` 暴露高层 API。
5. 增加 ProtocolChecker 和单元测试。
6. 将现有直接 fencei 用例迁移到新 API。
7. 删除常规测试中的原始 fencei 写入。
8. 保留一个明确标记为 negative test 的孤立 fencei 测试，用于证明 checker 能拒绝非法激励。

## 验收条件

- directed test 中不存在直接 `clock_reset.io_fencei.value` 写入。
- fencei、redirect 和 redirectFlush 可由同一 transaction ID 追踪。
- 缺少 redirect 时用例立即失败并输出诊断。
- 正常 fence.i transaction 能稳定完成。
- no-fence CCH-IFU-S1IN-017 用例保持 PASS。
- 合法 fence.i 场景重新验证异常传递行为。
