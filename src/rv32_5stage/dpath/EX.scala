// EX Stage: Execute
// Combinational logic only. Pipeline registers live in dpath.scala.
// ALU is isolated in its own object for easy replacement.
package Sodor
{
import chisel3._
import chisel3.util._
import Constants._
import Common._
// ALU is isolated here — replace this object to swap in a custom ALU.
object ALU {
  def apply(op1: UInt, op2: UInt, alu_fun: UInt, inst: UInt, xprlen: Int): UInt = {
    val shamt     = op2(4, 0)
    val adder_out = (op1 + op2)(xprlen - 1, 0)
    MuxCase(inst, Array(
      (alu_fun === ALU_ADD)    -> adder_out,
      (alu_fun === ALU_SUB)    -> (op1 - op2).asUInt(),
      (alu_fun === ALU_AND)    -> (op1 & op2).asUInt(),
      (alu_fun === ALU_OR)     -> (op1 | op2).asUInt(),
      (alu_fun === ALU_XOR)    -> (op1 ^ op2).asUInt(),
      (alu_fun === ALU_SLT)    -> (op1.asSInt() < op2.asSInt()).asUInt(),
      (alu_fun === ALU_SLTU)   -> (op1 < op2).asUInt(),
      (alu_fun === ALU_SLL)    -> ((op1 << shamt)(xprlen - 1, 0)).asUInt(),
      (alu_fun === ALU_SRA)    -> (op1.asSInt() >> shamt).asUInt(),
      (alu_fun === ALU_SRL)    -> (op1 >> shamt).asUInt(),
      (alu_fun === ALU_COPY_1) -> op1,
      (alu_fun === ALU_COPY_2) -> op2
    ))
  }
}
class EXInput(implicit val conf: SodorConfiguration) extends Bundle {
  val pc       = Input(UInt(conf.xprlen.W))
  val inst     = Input(UInt(conf.xprlen.W))
  val op1_data = Input(UInt(conf.xprlen.W))
  val op2_data = Input(UInt(conf.xprlen.W))
  val alu_fun  = Input(UInt(4.W))
  val wb_sel   = Input(UInt(2.W))
}
class EXOutput(implicit val conf: SodorConfiguration) extends Bundle {
  val alu_out          = Output(UInt(conf.xprlen.W))
  val adder_out        = Output(UInt(conf.xprlen.W))  // used for jump_reg_target
  val brjmp_target     = Output(UInt(conf.xprlen.W))
  val jump_reg_target  = Output(UInt(conf.xprlen.W))
  val pc_plus4         = Output(UInt(conf.xprlen.W))
  // branch comparisons (op1 vs rs2_data are done in dpath.scala using reg values)
}
class EXStage(implicit val conf: SodorConfiguration) extends Module {
  val io = IO(new Bundle {
    val in  = new EXInput()
    val out = new EXOutput()
  })
  val op1 = io.in.op1_data.asUInt()
  val op2 = io.in.op2_data.asUInt()
  val adder_out = (op1 + op2)(conf.xprlen - 1, 0)
  io.out.adder_out := adder_out
  io.out.alu_out := ALU(op1, op2, io.in.alu_fun, io.in.inst.asUInt(), conf.xprlen)
  // branch/jump targets
  io.out.brjmp_target    := io.in.pc + io.in.op2_data
  io.out.jump_reg_target := adder_out
  io.out.pc_plus4        := (io.in.pc + 4.U)(conf.xprlen - 1, 0)
}
}
