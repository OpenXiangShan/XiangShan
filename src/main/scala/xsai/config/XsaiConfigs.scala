/***************************************************************************************
* Copyright (c) 2024-2026 Beijing Institute of Open Source Chip (BOSC)
* Copyright (c) 2020-2026 Institute of Computing Technology, Chinese Academy of Sciences
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

package xsai.config

import cute.{CuteDebugParams, CuteParams, CuteParamsKey, CuteProfile}
import org.chipsalliance.cde.config.Config
import top.{DefaultConfig, MinimalConfig}
import xiangshan.XSTileKey
import xiangshan.ext.CoreExtPluginsKey
import xsai.plugin.XsaiCorePlugin

/**
 * Composable CDE Config mixin that attaches XSAI V3 to any XiangShan configuration.
 * Injects CuteParamsKey
 * and enables ExtProxyFu on IntSchd ALU0.
 */
object WithXSAI {
  def defaultCuteParams(params: XsaiParams, enableDifftest: Boolean = false): CuteParams = {
    val tensorMN = params.maxTileM.max(params.maxTileN)
    CuteParams(
      profile = CuteProfile.Minimal.copy(
        Tensor_MN = tensorMN,
        Tensor_K = params.maxTileK,
        MsyncRegs = params.numSyncRegs,
        Debug = CuteDebugParams.NoDebug,
      ),
      L2NBanks = 4,
      EnableDifftest = enableDifftest,
      EnableMatrixPrefetch = false,
    )
  }

  def makeConfig(params: XsaiParams, cuteParamsOpt: Option[CuteParams] = None): Config = {
    val plugin = new XsaiCorePlugin(params)
    new Config((site, _, up) => {
      case XsaiParamsKey => Some(params)
      case CuteParamsKey => cuteParamsOpt.getOrElse(
        defaultCuteParams(params, enableDifftest = site(xiangshan.DebugOptionsKey).EnableDifftest)
          .copy(L2NBanks = site(XSTileKey).head.L2NBanks)
      )
      case xscache.coupledL2.EnableMatrix => true
      case CoreExtPluginsKey => up(CoreExtPluginsKey) :+ plugin
      case XSTileKey => up(XSTileKey).map { tp =>
        require(tp.XLEN == 64, s"XSAI V3 requires RV64 (XLEN=64), got XLEN=${tp.XLEN}")
        val patchedL2 = tp.L2CacheParamsOpt.map { l2 =>
          if (!l2.respField.exists(_.isInstanceOf[xscache.coupledL2.AmeIndexField])) {
            l2.copy(respField = l2.respField :+ xscache.coupledL2.AmeIndexField())
          } else l2
        }
        tp.copy(
          HasExtExec       = tp.HasExtExec || plugin.enableExtExec,
          l2tlbParameters  = tp.l2tlbParameters.copy(
            ptwWidth = tp.l2tlbParameters.ptwWidth + (if (plugin.enableL2TlbPort) 1 else 0),
          ),
          L2CacheParamsOpt = patchedL2,
        )
      }
    })
  }
}

class WithXSAI(params: XsaiParams = XsaiParams(), cuteParamsOpt: Option[CuteParams] = None)
    extends Config(WithXSAI.makeConfig(params, cuteParamsOpt))

/** Minimal core with real CUTE and native matrix L2 ports. */
class XsaiVerifyConfig(n: Int = 1) extends Config(
  new WithXSAI() ++ new MinimalConfig(n)
)

/** Match the 16 sync registers used by xsai-env workloads and NEMU riscv64-matrix-xs-ref_defconfig. */
class XsaiCute128VerifyConfig(n: Int = 1, enableMs: Boolean = false) extends Config(
  new WithXSAI(XsaiParams(numSyncRegs = 16, enableMs = enableMs)) ++ new MinimalConfig(n)
)

/** Full Kunminghu preset: DefaultConfig + XSAI V3 (CuteV3 + SingleAddrUTlb(16) + StrictRobHead) */
class XsaiKunminghuConfig(n: Int = 1) extends Config(
  new WithXSAI() ++ new DefaultConfig(n)
)
