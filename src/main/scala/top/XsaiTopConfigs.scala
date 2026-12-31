/***************************************************************************************
* Copyright (c) 2024-2026 Beijing Institute of Open Source Chip (BOSC)
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
***************************************************************************************/

package top

import org.chipsalliance.cde.config.Config
import xscache.coupledL2.prefetch.CDPParameters
import xiangshan.XSTileKey

/** Top-level preset Config registration for XSAI V3 (selected via CONFIG=XsaiVerifyConfig / CONFIG=XsaiKunminghuConfig) */
class XsaiVerifyConfig(n: Int = 1) extends Config(new xsai.config.XsaiVerifyConfig(n))
/** MinimalConfig with the XSAI reference 512 KiB L2 and CuteProfile.Minimal. */
class XsaiMinimalMatrixConfig(n: Int = 1) extends XsaiMinimalMatrixBase(n, enableMs = false)
class XsaiMinimalMatrixMsConfig(n: Int = 1) extends XsaiMinimalMatrixBase(n, enableMs = true)

abstract class XsaiMinimalMatrixBase(n: Int, enableMs: Boolean) extends Config(
  new xsai.config.XsaiCute128VerifyConfig(n, enableMs).alter((_, _, up) => {
    case XSTileKey => up(XSTileKey).map { p =>
      p.copy(
        l2tlbParameters = p.l2tlbParameters.copy(dfilterSize = 48),
        L2CacheParamsOpt = p.L2CacheParamsOpt.map { l2 =>
          l2.copy(
            sets = 512,
            enableMCP2 = false,
            prefetch = l2.prefetch.filterNot(_.isInstanceOf[CDPParameters]),
          )
        },
        L2NBanks = 2,
      )
    }
  })
)
class XsaiCute128VerifyConfig(n: Int = 1) extends Config(new xsai.config.XsaiCute128VerifyConfig(n))
class XsaiKunminghuConfig(n: Int = 1) extends Config(new xsai.config.XsaiKunminghuConfig(n))
