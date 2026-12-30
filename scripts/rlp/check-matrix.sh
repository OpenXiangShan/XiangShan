#!/usr/bin/env bash
# Static checkpoints, not a proof of end-to-end dataflow. Requires ripgrep.
set -euo pipefail
export LC_ALL=C
root=${1:?directory containing LLC-backend/rtl/SimTop.fir for XS_RLP_QOS=1}
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
for llc in OpenLLC ZhuJiang; do
  for mc in dramsim3 yuquan; do
    dir=$root/$llc-$mc
    test ! -f "$dir/rc" || test "$(cat "$dir/rc")" = 0
    {
      echo 'connect io.tasks.txreq.bits.qos, _a_task_io_tasks_txreq_bits_qos_T_6'
      if [[ $llc == OpenLLC ]]; then
        echo 'connect io_task_bits_task.originQos, io.req.bits.qos'
        echo 'mux(_io_req_bits_req_qos_T, io.task.bits.originQos,'
        echo 'connect io_req_bits_req.qos, _io_req_bits_req_qos_T_1'
      else
        echo 'connect txreqBits.QoS, core_with_l2.io.decoupledCHI.tx.req.bits.qos'
        echo 'connect io.chiTask.bits.qos, io.rxReq.bits.QoS'
        echo 'connect io.txReq.bits.QoS, reg.task.qos'
        echo 'connect payloadEnqNext.info.qos, req.QoS'
        echo 'connect axi.ar.bits.qos, payload.info.qos'
        echo 'connect zhujiangMemMasterOut.ar.bits.qos, zhujiang_opt.m_axi_mem_0.arqos'
      fi
      if [[ $mc == dramsim3 ]]; then
        echo 'connect arQueue_io_deq_ready_helper.io.req.bits.qos, arQueue.io.deq.bits.qos'
      else
        echo 'connect mc.io.ario.arqos, Queue256_YuQuanAxiAddrBits_1.io.deq.bits.qos'
        echo 'connect UnSplitCommandQueue.io.enq.bits.qos, io.axi_ario.arqos'
      fi
    } | sort -u >"$tmp/want"
    rg --no-filename -Fo -f "$tmp/want" "$dir/rtl/SimTop.fir" | sort -u >"$tmp/got"
    diff -u "$tmp/want" "$tmp/got"
    echo "PASS $llc-$mc static CHIRRTL checkpoints=$(wc -l <"$tmp/got")"
  done
done
