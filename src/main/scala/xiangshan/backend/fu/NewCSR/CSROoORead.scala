package xiangshan.backend.fu.NewCSR

import xiangshan.backend.decode.isa.CSRs

object CSROoORead {
  private val ctrCsrReadList = List(
    CSRs.mctrctl, CSRs.sctrctl, CSRs.vsctrctl, CSRs.sctrstatus, CSRs.sctrdepth,
    CSRs.sireg2, CSRs.sireg3, CSRs.sireg4, CSRs.sireg5, CSRs.sireg6,
    CSRs.vsireg2, CSRs.vsireg3, CSRs.vsireg4, CSRs.vsireg5, CSRs.vsireg6,
  )

  /**
   * "Read only" CSRs that can be fully pipelined when read in CSRR instruction.
   * Only read by csr instructions.
   *
   * Note: SHOULD NOT CONTAIN VL and VLENB, since they have other decode results
   */
  val waitForwardCsrReadList = List(
    CSRs.fflags,
    CSRs.fcsr,
    CSRs.vxsat,
    CSRs.vcsr,
    CSRs.vstart,
    CSRs.sstatus,
    CSRs.vsstatus,
    CSRs.mstatus,
    CSRs.hstatus,
    CSRs.mnstatus,
    CSRs.dcsr,
    CSRs.vtype,
    CSRs.mireg,
    CSRs.sireg,
    CSRs.vsireg,
    CSRs.mtopi,
    CSRs.stopi,
    CSRs.vstopi,
    CSRs.mtopei,
    CSRs.stopei,
    CSRs.vstopei,
    CSRs.mip,
    CSRs.sip,
    CSRs.vsip,
    CSRs.hip,
    CSRs.hvip,
    CSRs.mvip,
  ) ++ ctrCsrReadList
  val blockBackwardCsrReadList = List(
    CSRs.mireg,
    CSRs.sireg,
    CSRs.vsireg,
    CSRs.mtopi,
    CSRs.stopi,
    CSRs.vstopi,
    CSRs.mtopei,
    CSRs.stopei,
    CSRs.vstopei,
    CSRs.mip,
    CSRs.sip,
    CSRs.vsip,
    CSRs.hip,
    CSRs.hvip,
    CSRs.mvip,
  ) ++ ctrCsrReadList
  def fullCSRList: List[Int] = (0 until 0x1000).toList
}
