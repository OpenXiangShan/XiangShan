/***************************************************************************************
* Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
* Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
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

package xiangshan.backend

import xiangshan.backend.datapath.DataConfig.{FpData, IntData, VecData}
import xiangshan.backend.datapath.RdConfig._
import xiangshan.backend.datapath.WakeUpConfig
import xiangshan.backend.datapath.WbConfig._
import xiangshan.backend.exu.ExeUnitParams
import xiangshan.backend.fu.FuConfig._
import xiangshan.backend.issue._
import xiangshan.backend.regfile.PregParams

object KmhV5ForwardSchdParams {
  def intSchdParams(
    intPreg: PregParams,
    intSchdVlWbPort: Int = 0,
    issueQueueSize: Int = 20,
    issueQueueCompEntrySize: Int = 12,
  ): SchdBlockParams = {
    require(intPreg.dataCfg == IntData(), s"Expected IntData PregParams, got ${intPreg.dataCfg}")
    implicit val schdType: SchedulerType = IntScheduler()
    SchdBlockParams(
      Seq(
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "ALU0",
              Seq(AluCfg, CsrCfg, FenceCfg, LinkCfg),
              Seq(IntWB(port = 0, 0)),
              Seq(Seq(IntRD(0, 0)), Seq(IntRD(1, 0))),
              true,
              2,
            ),
            ExeUnitParams("BJU0", Seq(BrhCfg, NJmpCfg), Seq(), Seq(Seq(IntRD(1, 1)), Seq(IntRD(7, 2)))),
          ),
          numEntries = 18,
          numEnq = 2,
          numComp = 10,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "ALU1",
              Seq(AluCfg, DivCfg),
              Seq(IntWB(port = 1, 0)),
              Seq(Seq(IntRD(2, 0)), Seq(IntRD(3, 0))),
              true,
              2,
            ),
            ExeUnitParams("BJU1", Seq(BrhCfg, NJmpCfg), Seq(), Seq(Seq(IntRD(3, 1)), Seq(IntRD(9, 2)))),
          ),
          numEntries = 18,
          numEnq = 2,
          numComp = 10,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "ALU2",
              Seq(AluCfg, I2fCfg),
              Seq(IntWB(port = 2, 0), FpWB(port = 0, 1)),
              Seq(Seq(IntRD(4, 0)), Seq(IntRD(5, 0))),
              true,
              2,
            ),
            ExeUnitParams("BJU2", Seq(BrhCfg, NJmpCfg), Seq(), Seq(Seq(IntRD(5, 1)), Seq(IntRD(11, 2)))),
          ),
          numEntries = 18,
          numEnq = 2,
          numComp = 10,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "ALU3",
              Seq(AluCfg, BkuCfg, VSetCfg),
              Seq(IntWB(port = 3, 0)),
              Seq(Seq(IntRD(6, 0)), Seq(IntRD(7, 1))),
              true,
              2,
              vlRD = VlRD(10, 0),
              vlWB = VlWB(port = intSchdVlWbPort, 0),
            )
          ),
          numEntries = issueQueueSize,
          numEnq = 2,
          numComp = issueQueueCompEntrySize,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "ALU4",
              Seq(AluCfg, MulCfg),
              Seq(IntWB(port = 4, 0)),
              Seq(Seq(IntRD(8, 0)), Seq(IntRD(9, 1))),
              true,
              2,
            )
          ),
          numEntries = issueQueueSize,
          numEnq = 2,
          numComp = issueQueueCompEntrySize,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "ALU5",
              Seq(AluCfg, MulCfg),
              Seq(IntWB(port = 5, 0)),
              Seq(Seq(IntRD(10, 0)), Seq(IntRD(11, 1))),
              true,
              2,
            )
          ),
          numEntries = issueQueueSize,
          numEnq = 2,
          numComp = issueQueueCompEntrySize,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "ALU6",
              Seq(AluCfg),
              Seq(IntWB(port = 6, 0)),
              Seq(Seq(IntRD(12, 0)), Seq(IntRD(13, 1))),
              true,
              2,
            )
          ),
          numEntries = issueQueueSize,
          numEnq = 2,
          numComp = issueQueueCompEntrySize,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "ALU7",
              Seq(AluCfg),
              Seq(IntWB(port = 7, 0)),
              Seq(Seq(IntRD(14, 0)), Seq(IntRD(15, 0))),
              true,
              2,
            )
          ),
          numEntries = issueQueueSize,
          numEnq = 2,
          numComp = issueQueueCompEntrySize,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "LDU0",
              Seq(LduCfg),
              Seq(IntWB(8, 0), FpWB(6, 0), VfWB(0, 0)),
              Seq(Seq(IntRD(7, 0))),
              true,
              2,
              vlRD = VlRD(4, 0),
              v0WB = V0WB(4, 0),
              v0RD = V0RD(4, 0),
            )
          ),
          numEntries = 20,
          numEnq = 2,
          numComp = 12,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "LDU1",
              Seq(LduCfg),
              Seq(IntWB(9, 0), FpWB(7, 0), VfWB(1, 0)),
              Seq(Seq(IntRD(9, 0))),
              true,
              2,
              vlRD = VlRD(5, 0),
              v0WB = V0WB(5, 0),
              v0RD = V0RD(5, 0),
            )
          ),
          numEntries = 20,
          numEnq = 2,
          numComp = 12,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "LDU2",
              Seq(LduCfg),
              Seq(IntWB(10, 0), FpWB(8, 0), VfWB(2, 0)),
              Seq(Seq(IntRD(11, 0))),
              true,
              2,
              vlRD = VlRD(6, 0),
              v0WB = V0WB(6, 0),
              v0RD = V0RD(6, 0),
            )
          ),
          numEntries = 20,
          numEnq = 2,
          numComp = 12,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "LDU3",
              Seq(LduCfg),
              Seq(IntWB(11, 0), FpWB(9, 0), VfWB(3, 0)),
              Seq(Seq(IntRD(13, 0))),
              true,
              2,
              vlRD = VlRD(7, 0),
              v0WB = V0WB(7, 0),
              v0RD = V0RD(7, 0),
            )
          ),
          numEntries = 20,
          numEnq = 2,
          numComp = 12,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "STA0",
              Seq(StaCfg, MouCfg),
              Seq(FakeIntWB()),
              Seq(Seq(IntRD(6, 1))),
              vlRD = VlRD(8, 0),
              v0RD = V0RD(8, 0),
            )
          ),
          numEntries = 16,
          numEnq = 2,
          numComp = 12,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "STA1",
              Seq(StaCfg, MouCfg),
              Seq(FakeIntWB()),
              Seq(Seq(IntRD(8, 1))),
              vlRD = VlRD(9, 0),
              v0RD = V0RD(9, 0),
            )
          ),
          numEntries = 16,
          numEnq = 2,
          numComp = 12,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams("STD0", Seq(StdCfg, MoudCfg), Seq(), Seq(Seq(IntRD(0, 1), FpRD(18, 0))))
          ),
          numEntries = 16,
          numEnq = 2,
          numComp = 12,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams("STD1", Seq(StdCfg, MoudCfg), Seq(), Seq(Seq(IntRD(2, 1), FpRD(19, 0))))
          ),
          numEntries = 16,
          numEnq = 2,
          numComp = 12,
        ),
      ),
      numPregs = intPreg.numEntries,
      numDeqOutside = 0,
      schdType = schdType,
      rfDataWidth = intPreg.dataCfg.dataWidth,
    )
  }

  def fpSchdParams(fpPreg: PregParams): SchdBlockParams = {
    require(fpPreg.dataCfg == FpData(), s"Expected FpData PregParams, got ${fpPreg.dataCfg}")
    implicit val schdType: SchedulerType = FpScheduler()
    SchdBlockParams(
      Seq(
        // FcmpCfg and FcvtCfg must be in the same ExuUnit because they both need to write to the integer register file.
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "FEX0",
              Seq(FaluCfg, FmulCfg, FcvtCfg, FcmpCfg),
              Seq(FpWB(port = 0, 0), IntWB(port = 3, 1)),
              Seq(Seq(FpRD(0, 0)), Seq(FpRD(1, 0)), Seq(FpRD(2, 0))),
            )
          ),
          numEntries = 20,
          numEnq = 2,
          numComp = 18,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "FEX1",
              Seq(FaluCfg, FmulCfg, FdivCfg),
              Seq(FpWB(port = 1, 0)),
              Seq(Seq(FpRD(3, 0)), Seq(FpRD(4, 0)), Seq(FpRD(5, 0))),
            )
          ),
          numEntries = 20,
          numEnq = 2,
          numComp = 18,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "FEX2",
              Seq(FaluCfg, FmulCfg, FdivCfg),
              Seq(FpWB(port = 2, 0)),
              Seq(Seq(FpRD(6, 0)), Seq(FpRD(7, 0)), Seq(FpRD(8, 0))),
            )
          ),
          numEntries = 20,
          numEnq = 2,
          numComp = 18,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "FEX3",
              Seq(FaluCfg, FmulCfg),
              Seq(FpWB(port = 3, 0)),
              Seq(Seq(FpRD(9, 0)), Seq(FpRD(10, 0)), Seq(FpRD(11, 0))),
            )
          ),
          numEntries = 20,
          numEnq = 2,
          numComp = 18,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "FEX4",
              Seq(FaluCfg, FmulCfg),
              Seq(FpWB(port = 4, 0)),
              Seq(Seq(FpRD(12, 0)), Seq(FpRD(13, 0)), Seq(FpRD(14, 0))),
            )
          ),
          numEntries = 20,
          numEnq = 2,
          numComp = 18,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "FEX5",
              Seq(FaluCfg, FmulCfg),
              Seq(FpWB(port = 5, 0)),
              Seq(Seq(FpRD(15, 0)), Seq(FpRD(16, 0)), Seq(FpRD(17, 0))),
            )
          ),
          numEntries = 20,
          numEnq = 2,
          numComp = 18,
        ),
      ),
      numPregs = fpPreg.numEntries,
      numDeqOutside = 0,
      schdType = schdType,
      rfDataWidth = fpPreg.dataCfg.dataWidth,
    )
  }

  def vecSchdParams(vfPreg: PregParams): SchdBlockParams = {
    require(vfPreg.dataCfg == VecData(), s"Expected VecData PregParams, got ${vfPreg.dataCfg}")
    implicit val schdType: SchedulerType = VecScheduler()
    SchdBlockParams(
      Seq(
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "VFEX0",
              Seq(VialuCfg, VimacCfg, VmoveCfg, VfcvtCfg, VfmacCfg),
              Seq(VfWB(port = 4, 0), IntWB(port = 4, 1), FpWB(port = 9, 0)),
              Seq(Seq(VfRD(0, 0), FpRD(20, 0)), Seq(VfRD(1, 0)), Seq(VfRD(2, 0))),
              vlRD = VlRD(0, 0),
              v0WB = V0WB(0, 0),
              v0RD = V0RD(0, 0),
            )
          ),
          numEntries = 16,
          numEnq = 2,
          numComp = 14,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "VFEX1",
              Seq(VialuCfg, VidivCfg, VfmacCfg, VfdivCfg),
              Seq(VfWB(port = 5, 0)),
              Seq(Seq(VfRD(3, 0), FpRD(21, 0)), Seq(VfRD(4, 0)), Seq(VfRD(5, 0))),
              vlRD = VlRD(1, 0),
              v0WB = V0WB(1, 0),
              v0RD = V0RD(1, 0),
            )
          ),
          numEntries = 16,
          numEnq = 2,
          numComp = 14,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "VFEX2",
              Seq(VialuCfg),
              Seq(VfWB(port = 6, 0)),
              Seq(Seq(VfRD(6, 0)), Seq(VfRD(7, 0)), Seq(VfRD(8, 0))),
              vlRD = VlRD(2, 0),
              v0WB = V0WB(2, 0),
              v0RD = V0RD(2, 0),
            )
          ),
          numEntries = 16,
          numEnq = 2,
          numComp = 14,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "VFEX3",
              Seq(VialuCfg),
              Seq(VfWB(port = 7, 0)),
              Seq(Seq(VfRD(9, 0)), Seq(VfRD(10, 0)), Seq(VfRD(11, 0))),
              vlRD = VlRD(3, 0),
              v0WB = V0WB(3, 0),
              v0RD = V0RD(3, 0),
            )
          ),
          numEntries = 16,
          numEnq = 2,
          numComp = 14,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "VSTD0",
              Seq(VStdCfg),
              Seq(),
              Seq(Seq(VfRD(12, 0))),
            )
          ),
          numEntries = 16,
          numEnq = 2,
          numComp = 14,
        ),
        IssueBlockParams(
          Seq(
            ExeUnitParams(
              "VSTD1",
              Seq(VStdCfg),
              Seq(),
              Seq(Seq(VfRD(13, 0))),
            )
          ),
          numEntries = 16,
          numEnq = 2,
          numComp = 14,
        ),
      ),
      numPregs = vfPreg.numEntries,
      numDeqOutside = 0,
      schdType = schdType,
      rfDataWidth = vfPreg.dataCfg.dataWidth,
    )
  }

  def iqWakeUpParams: Seq[WakeUpConfig] = {
    Seq(
      WakeUpConfig(
        Seq("ALU0", "ALU1", "ALU2", "ALU3", "ALU4", "ALU5", "ALU6", "ALU7", "LDU0", "LDU1", "LDU2", "LDU3") ->
          Seq(
            "ALU0", "ALU1", "ALU2", "ALU3", "ALU4", "ALU5", "ALU6", "ALU7",
            "LDU0", "LDU1", "LDU2", "LDU3",
            "STA0", "STA1", "STD0", "STD1",
            "BJU0", "BJU1", "BJU2",
          )
      ),
      WakeUpConfig(
        Seq("FEX0", "FEX1", "FEX2", "FEX3", "FEX4", "FEX5") ->
          Seq("FEX0", "FEX1", "FEX2", "FEX3", "FEX4", "FEX5")
      ),
      // TODO load wakeup to fp delay 1 cycle
      WakeUpConfig(
        Seq("LDU0", "LDU1", "LDU2", "LDU3") ->
          Seq("FEX0", "FEX1", "FEX2", "FEX3", "FEX4", "FEX5")
      ),
      // TODO fp wakeup to std delay 1 cycle
      WakeUpConfig(
        Seq("FEX0", "FEX1", "FEX2", "FEX3", "FEX4", "FEX5") ->
          Seq("STD0", "STD1")
      ),
    ).flatten
  }
}
