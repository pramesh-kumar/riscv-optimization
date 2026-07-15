// ID Stage: Instruction Decode
// Combinational logic only. Pipeline registers live in dpath.scala.
package Sodor
{
import chisel3._
import chisel3.util._
import Constants._
import Common._
class IDInput(implicit val conf: SodorConfiguration) extends Bundle {
  val inst         = Input(UInt(conf.xprlen.W))
  val pc           = Input(UInt(conf.xprlen.W))
  // control signals
  val op1_sel      = Input(UInt(2.W))
  val op2_sel      = Input(UInt(3.W))
  // bypass data from later stages
  val exe_wbaddr   = Input(UInt(5.W))
  val exe_rf_wen   = Input(Bool())
  val exe_alu_out  = Input(UInt(conf.xprlen.W))
  val mem_wbaddr   = Input(UInt(conf.xprlen.W))
  val mem_rf_wen   = Input(Bool())
  val mem_wbdata   = Input(UInt(conf.xprlen.W))
  val wb_wbaddr    = Input(UInt(conf.xprlen.W))
  val wb_rf_wen    = Input(Bool())
  val wb_wbdata    = Input(UInt(conf.xprlen.W))
  // register file read ports (driven from regfile in dpath.scala)
  val rf_rs1_data  = Input(UInt(conf.xprlen.W))
  val rf_rs2_data  = Input(UInt(conf.xprlen.W))
}
class IDOutput(implicit val conf: SodorConfiguration) extends Bundle {
  val rs1_addr  = Output(UInt(5.W))
  val rs2_addr  = Output(UInt(5.W))
  val wbaddr    = Output(UInt(5.W))
  val op1_data  = Output(UInt(conf.xprlen.W))
  val op2_data  = Output(UInt(conf.xprlen.W))
  val rs2_data  = Output(UInt(conf.xprlen.W))
}
class IDStage(implicit val conf: SodorConfiguration) extends Module {
  val io = IO(new Bundle {
    val in  = new IDInput()
    val out = new IDOutput()
  })
  val inst = io.in.inst
  val rs1_addr = inst(19, 15)
  val rs2_addr = inst(24, 20)
  val wbaddr   = inst(11, 7)
  io.out.rs1_addr := rs1_addr
  io.out.rs2_addr := rs2_addr
  io.out.wbaddr   := wbaddr
  // immediates
  val imm_itype  = inst(31, 20)
  val imm_stype  = Cat(inst(31, 25), inst(11, 7))
  val imm_sbtype = Cat(inst(31), inst(7), inst(30, 25), inst(11, 8))
  val imm_utype  = inst(31, 12)
  val imm_ujtype = Cat(inst(31), inst(19, 12), inst(20), inst(30, 21))
  val imm_z      = Cat(Fill(27, 0.U), inst(19, 15))
  val imm_itype_sext  = Cat(Fill(20, imm_itype(11)),  imm_itype)
  val imm_stype_sext  = Cat(Fill(20, imm_stype(11)),  imm_stype)
  val imm_sbtype_sext = Cat(Fill(19, imm_sbtype(11)), imm_sbtype, 0.U)
  val imm_utype_sext  = Cat(imm_utype, Fill(12, 0.U))
  val imm_ujtype_sext = Cat(Fill(11, imm_ujtype(19)), imm_ujtype, 0.U)
  // OP2 immediate mux
  val alu_op2 = MuxCase(0.U, Array(
    (io.in.op2_sel === OP2_RS2)    -> io.in.rf_rs2_data,
    (io.in.op2_sel === OP2_ITYPE)  -> imm_itype_sext,
    (io.in.op2_sel === OP2_STYPE)  -> imm_stype_sext,
    (io.in.op2_sel === OP2_SBTYPE) -> imm_sbtype_sext,
    (io.in.op2_sel === OP2_UTYPE)  -> imm_utype_sext,
    (io.in.op2_sel === OP2_UJTYPE) -> imm_ujtype_sext
  )).asUInt()
  if (USE_FULL_BYPASSING) {
    io.out.op1_data := MuxCase(io.in.rf_rs1_data, Array(
      (io.in.op1_sel === OP1_IMZ) -> imm_z,
      (io.in.op1_sel === OP1_PC)  -> io.in.pc,
      ((io.in.exe_wbaddr === rs1_addr) && (rs1_addr =/= 0.U) && io.in.exe_rf_wen) -> io.in.exe_alu_out,
      ((io.in.mem_wbaddr === rs1_addr) && (rs1_addr =/= 0.U) && io.in.mem_rf_wen) -> io.in.mem_wbdata,
      ((io.in.wb_wbaddr  === rs1_addr) && (rs1_addr =/= 0.U) && io.in.wb_rf_wen)  -> io.in.wb_wbdata
    ))
    io.out.op2_data := MuxCase(alu_op2, Array(
      ((io.in.exe_wbaddr === rs2_addr) && (rs2_addr =/= 0.U) && io.in.exe_rf_wen && (io.in.op2_sel === OP2_RS2)) -> io.in.exe_alu_out,
      ((io.in.mem_wbaddr === rs2_addr) && (rs2_addr =/= 0.U) && io.in.mem_rf_wen && (io.in.op2_sel === OP2_RS2)) -> io.in.mem_wbdata,
      ((io.in.wb_wbaddr  === rs2_addr) && (rs2_addr =/= 0.U) && io.in.wb_rf_wen  && (io.in.op2_sel === OP2_RS2)) -> io.in.wb_wbdata
    ))
    io.out.rs2_data := MuxCase(io.in.rf_rs2_data, Array(
      ((io.in.exe_wbaddr === rs2_addr) && (rs2_addr =/= 0.U) && io.in.exe_rf_wen) -> io.in.exe_alu_out,
      ((io.in.mem_wbaddr === rs2_addr) && (rs2_addr =/= 0.U) && io.in.mem_rf_wen) -> io.in.mem_wbdata,
      ((io.in.wb_wbaddr  === rs2_addr) && (rs2_addr =/= 0.U) && io.in.wb_rf_wen)  -> io.in.wb_wbdata
    ))
  } else {
    io.out.op1_data := MuxCase(io.in.rf_rs1_data, Array(
      (io.in.op1_sel === OP1_IMZ) -> imm_z,
      (io.in.op1_sel === OP1_PC)  -> io.in.pc
    ))
    io.out.rs2_data := io.in.rf_rs2_data
    io.out.op2_data := alu_op2
  }
}
}
