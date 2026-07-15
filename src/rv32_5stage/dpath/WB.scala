// WB Stage: Write Back
// Combinational logic only. Pipeline registers live in dpath.scala.
// This stage is a structural placeholder; the actual register file write
// is driven from wb_reg_* in dpath.scala.
package Sodor
{
import chisel3._
import chisel3.util._
import Constants._
import Common._
class WBInput(implicit val conf: SodorConfiguration) extends Bundle {
  val wbaddr    = Input(UInt(conf.xprlen.W))
  val wbdata    = Input(UInt(conf.xprlen.W))
  val rf_wen    = Input(Bool())
}
class WBOutput(implicit val conf: SodorConfiguration) extends Bundle {
  val wbaddr    = Output(UInt(conf.xprlen.W))
  val wbdata    = Output(UInt(conf.xprlen.W))
  val rf_wen    = Output(Bool())
}
class WBStage(implicit val conf: SodorConfiguration) extends Module {
  val io = IO(new Bundle {
    val in  = new WBInput()
    val out = new WBOutput()
  })
  io.out.wbaddr := io.in.wbaddr
  io.out.wbdata := io.in.wbdata
  io.out.rf_wen := io.in.rf_wen
}
}
