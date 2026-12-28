package xiangshan.backend.fu

import chisel3._
import chiseltest._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.DefaultConfig
import xiangshan.cache.mmu.TlbCmd

class PMPDebugModuleTest extends AnyFlatSpec with ChiselScalatestTester {
  implicit private val config: Parameters = new DefaultConfig

  private val debugStart = BigInt("38020000", 16)
  private val debugEnd = debugStart + 0xfff
  private val torEnd = (debugEnd + 1) >> 2

  private def pokeEntry(entry: PMPEntry, a: Int = 0, r: Boolean = false, w: Boolean = false,
                        x: Boolean = false, locked: Boolean = false): Unit = {
    entry.cfg.l.poke(locked.B)
    entry.cfg.c.poke(false.B)
    entry.cfg.atomic.poke(false.B)
    entry.cfg.a.poke(a.U)
    entry.cfg.x.poke(x.B)
    entry.cfg.w.poke(w.B)
    entry.cfg.r.poke(r.B)
    entry.addr.poke((if (a == 1) torEnd else BigInt(0)).U)
    entry.mask.poke(0.U)
  }

  private def initialize(env: PMPCheckerEnv): Unit = {
    env.keyIDen.poke(false.B)
    env.cmode.poke(false.B)
    env.mode.poke(3.U)
    env.debug.poke(true.B)
    env.pmp.foreach(pokeEntry(_))
    env.pma.foreach(pokeEntry(_))
  }

  behavior of "Debug Module PMP/PMA permissions"

  it should "allow Debug Mode fetches and data accesses despite locked PMP and restrictive PMA" in {
    for (leaveHitMux <- Seq(false, true)) {
      test(new PMPChecker(lgMaxSize = 4, sameCycle = !leaveHitMux, leaveHitMux = leaveHitMux)) { dut =>
        initialize(dut.io.check_env)
        dut.io.req.valid.poke(true.B)

        def check(addr: BigInt, size: Int, cmd: UInt, debug: Boolean, denied: Boolean): Unit = {
          dut.io.check_env.debug.poke(debug.B)
          dut.io.req.bits.addr.poke(addr.U)
          dut.io.req.bits.size.poke(size.U)
          dut.io.req.bits.cmd.poke(cmd)
          if (leaveHitMux) dut.clock.step()
          if (cmd.litValue == TlbCmd.exec.litValue) dut.io.resp.instr.expect(denied.B)
          else if (cmd.litValue == TlbCmd.read.litValue) dut.io.resp.ld.expect(denied.B)
          else dut.io.resp.st.expect(denied.B)
          dut.io.resp.mmio.expect(true.B)
        }

        // A locked PMP entry takes priority over M-mode pass-through.
        pokeEntry(dut.io.check_env.pmp(0), a = 1, locked = true)
        pokeEntry(dut.io.check_env.pma(0), a = 1, r = true, w = true, x = true)
        check(debugStart + 0x800, 2, TlbCmd.exec, debug = true, denied = false)
        check(debugStart + 0x380, 3, TlbCmd.read, debug = true, denied = false)
        check(debugStart + 0x380, 3, TlbCmd.write, debug = true, denied = false)
        check(debugStart + 0x800, 2, TlbCmd.exec, debug = false, denied = true)

        // A restrictive hart-local PMA entry must not block the Debug ROM.
        pokeEntry(dut.io.check_env.pmp(0))
        pokeEntry(dut.io.check_env.pma(0), a = 1)
        check(debugStart + 0x800, 2, TlbCmd.exec, debug = true, denied = false)
        check(debugStart + 0x380, 3, TlbCmd.read, debug = true, denied = false)
        check(debugStart + 0x380, 3, TlbCmd.write, debug = true, denied = false)

        // S/U effective data privilege must not make the PMP default deny Debug Mode accesses.
        pokeEntry(dut.io.check_env.pma(0), a = 1, r = true, w = true, x = true)
        dut.io.check_env.mode.poke(0.U)
        check(debugStart + 0x380, 3, TlbCmd.read, debug = true, denied = false)
        check(debugStart + 0x380, 3, TlbCmd.write, debug = true, denied = false)

        // The override is limited to accesses wholly inside the Debug Module window.
        dut.io.check_env.mode.poke(3.U)
        pokeEntry(dut.io.check_env.pma(0), a = 1)
        check(debugEnd - 7, 4, TlbCmd.read, debug = true, denied = true)
        check(debugEnd + 1, 0, TlbCmd.read, debug = true, denied = true)
      }
    }
  }

  it should "return Debug Mode R/W/X permissions through PMPCheckerv2" in {
    test(new PMPCheckerv2(lgMaxSize = 4, sameCycle = true)) { dut =>
      initialize(dut.io.check_env)
      dut.io.req.valid.poke(true.B)
      dut.io.req.bits.addr.poke((debugStart + 0x800).U)
      dut.io.req.bits.size.poke(2.U)
      dut.io.req.bits.cmd.poke(TlbCmd.exec)
      pokeEntry(dut.io.check_env.pmp(0), a = 1, locked = true)
      pokeEntry(dut.io.check_env.pma(0), a = 1)
      dut.io.resp.r.expect(true.B)
      dut.io.resp.w.expect(true.B)
      dut.io.resp.x.expect(true.B)
      dut.io.resp.c.expect(false.B)
      dut.io.check_env.debug.poke(false.B)
      dut.io.resp.x.expect(false.B)
    }
  }
}
