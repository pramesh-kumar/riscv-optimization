// EX Stage: Execute
// Combinational logic only. Pipeline registers live in dpath.scala.
// ALU is isolated in its own object for easy replacement.
package Sodor
{
import chisel3._
import chisel3.util._
import Constants._
import Common._

object FragmentAdder {
  def add8(a: UInt, b: UInt, cin: Bool): (UInt, Bool) = {
    val sum_raw = Cat(0.U(1.W), a) + Cat(0.U(1.W), b) + cin.asUInt
    (sum_raw(7, 0), sum_raw(8))
  }

  def apply(op1: UInt, op2: UInt): UInt = {
    val (sum0, cout0) = add8(op1(7, 0),   op2(7, 0),   false.B)
    val (sum1, cout1) = add8(op1(15, 8),  op2(15, 8),  cout0)
    val (sum2, cout2) = add8(op1(23, 16), op2(23, 16), cout1)
    val (sum3, cout3) = add8(op1(31, 24), op2(31, 24), cout2)
    
    Cat(sum3, sum2, sum1, sum0)
  }
}

object FragmentSubtractor {
  def sub8(a: UInt, b: UInt, bin: Bool): (UInt, Bool) = {
    val res = Cat(0.U(1.W), a) - Cat(0.U(1.W), b) - bin.asUInt
    (res(7, 0), res(8))
  }

  def apply(op1: UInt, op2: UInt): UInt = {
    val (diff0, bout0) = sub8(op1(7, 0),   op2(7, 0),   false.B)
    val (diff1, bout1) = sub8(op1(15, 8),  op2(15, 8),  bout0)
    val (diff2, bout2) = sub8(op1(23, 16), op2(23, 16), bout1)
    val (diff3, bout3) = sub8(op1(31, 24), op2(31, 24), bout2)
    
    Cat(diff3, diff2, diff1, diff0)
  }
}

// ALU is isolated here — replace this object to swap in a custom ALU.
object ALU {
  def apply(op1: UInt, op2: UInt, alu_fun: UInt, inst: UInt, xprlen: Int): UInt = {
    val shamt     = op2(4, 0)
    val adder_out = FragmentAdder(op1, op2)
    MuxCase(inst, Array(
      (alu_fun === ALU_ADD)    -> adder_out,
      (alu_fun === ALU_SUB)    -> FragmentSubtractor(op1, op2),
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
  val adder_out = FragmentAdder(op1, op2)
  io.out.adder_out := adder_out
  io.out.alu_out := ALU(op1, op2, io.in.alu_fun, io.in.inst.asUInt(), conf.xprlen)
  // branch/jump targets
  io.out.brjmp_target    := io.in.pc + io.in.op2_data
  io.out.jump_reg_target := adder_out
  io.out.pc_plus4        := (io.in.pc + 4.U)(conf.xprlen - 1, 0)
}
}
