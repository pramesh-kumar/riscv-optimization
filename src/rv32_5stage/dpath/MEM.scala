// MEM Stage: Memory / CSR
// Combinational logic only. Pipeline registers live in dpath.scala.
package Sodor
{
import chisel3._
import chisel3.util._
import Constants._
import Common._
class MEMInput(implicit val conf: SodorConfiguration) extends Bundle {
  val pc          = Input(UInt(conf.xprlen.W))
  val inst        = Input(UInt(conf.xprlen.W))
  val alu_out     = Input(UInt(conf.xprlen.W))
  val rs2_data    = Input(UInt(conf.xprlen.W))
  val wbaddr      = Input(UInt(conf.xprlen.W))
  val rs1_addr    = Input(UInt(conf.xprlen.W))
  val rs2_addr    = Input(UInt(conf.xprlen.W))
  val op1_data    = Input(UInt(conf.xprlen.W))
  val op2_data    = Input(UInt(conf.xprlen.W))
  val ctrl_rf_wen  = Input(Bool())
  val ctrl_mem_val = Input(Bool())
  val ctrl_mem_fcn = Input(UInt(2.W))
  val ctrl_mem_typ = Input(UInt(3.W))
  val ctrl_wb_sel  = Input(UInt(2.W))
  val ctrl_csr_cmd = Input(UInt(CSR.SZ))
  // from dmem response
  val dmem_rdata   = Input(UInt(conf.xprlen.W))
  // from CSR
  val csr_rdata    = Input(UInt(conf.xprlen.W))
}
class MEMOutput(implicit val conf: SodorConfiguration) extends Bundle {
  val wbdata       = Output(UInt(conf.xprlen.W))
  // dmem request signals (driven directly to io.dmem in dpath.scala)
  val dmem_addr    = Output(UInt(conf.xprlen.W))
  val dmem_data    = Output(UInt(conf.xprlen.W))
}
class MEMStage(implicit val conf: SodorConfiguration) extends Module {
  val io = IO(new Bundle {
    val in  = new MEMInput()
    val out = new MEMOutput()
  })
  // WB data mux
  io.out.wbdata := MuxCase(io.in.alu_out, Array(
    (io.in.ctrl_wb_sel === WB_ALU) -> io.in.alu_out,
    (io.in.ctrl_wb_sel === WB_PC4) -> io.in.alu_out,
    (io.in.ctrl_wb_sel === WB_MEM) -> io.in.dmem_rdata,
    (io.in.ctrl_wb_sel === WB_CSR) -> io.in.csr_rdata
  ))
  io.out.dmem_addr := io.in.alu_out
  io.out.dmem_data := io.in.rs2_data
}
}
