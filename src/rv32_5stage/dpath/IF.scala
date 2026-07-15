// IF Stage: Instruction Fetch
// Combinational logic only. Pipeline registers live in dpath.scala.
package Sodor
{
import chisel3._
import chisel3.util._
import Constants._
import Common._
class IFInput(implicit val conf: SodorConfiguration) extends Bundle {
  val pc        = Input(UInt(conf.xprlen.W))
  val pc_sel    = Input(UInt(2.W))
  val brjmp_target    = Input(UInt(conf.xprlen.W))
  val jump_reg_target = Input(UInt(conf.xprlen.W))
  val exception_target = Input(UInt(conf.xprlen.W))
  val fencei    = Input(Bool())
  val dec_stall = Input(Bool())
  val full_stall = Input(Bool())
  val pipeline_kill = Input(Bool())
}
class IFOutput(implicit val conf: SodorConfiguration) extends Bundle {
  val pc_next   = Output(UInt(conf.xprlen.W))
  val pc_plus4  = Output(UInt(conf.xprlen.W))
}
class IFStage(implicit val conf: SodorConfiguration) extends Module {
  val io = IO(new Bundle {
    val in  = new IFInput()
    val out = new IFOutput()
  })
  val pc_plus4 = io.in.pc + 4.U(conf.xprlen.W)
  io.out.pc_plus4 := pc_plus4
  val pc_next = Mux(io.in.pc_sel === PC_4,     pc_plus4,
                Mux(io.in.pc_sel === PC_BRJMP, io.in.brjmp_target,
                Mux(io.in.pc_sel === PC_JALR,  io.in.jump_reg_target,
                                               io.in.exception_target)))
  // fencei: re-fetch current PC
  io.out.pc_next := Mux(
    io.in.fencei && io.in.pc_sel === PC_4 &&
    !io.in.dec_stall && !io.in.full_stall && !io.in.pipeline_kill,
    io.in.pc,
    pc_next)
}
}
