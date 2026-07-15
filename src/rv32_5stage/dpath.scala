//**************************************************************************
// RISCV Processor 5-Stage Datapath
//--------------------------------------------------------------------------
//
// Christopher Celio
// 2012 Jan 13
//
// TODO refactor stall, kill, fencei, flush signals. They're more confusing than they need to be.

package Sodor
{

import chisel3._
import chisel3.util._


import Constants._
import Common._

class DatToCtlIo(implicit val conf: SodorConfiguration) extends Bundle()
{
   val dec_inst    = Output(UInt(conf.xprlen.W))
   val exe_br_eq   = Output(Bool())
   val exe_br_lt   = Output(Bool())
   val exe_br_ltu  = Output(Bool())
   val exe_br_type = Output(UInt(4.W))

   val mem_ctrl_dmem_val = Output(Bool())

   val csr_eret = Output(Bool())
   override def cloneType = { new DatToCtlIo().asInstanceOf[this.type] }
}

class DpathIo(implicit val conf: SodorConfiguration) extends Bundle()
{
   val ddpath = Flipped(new DebugDPath())
   val imem = new MemPortIo(conf.xprlen)
   val dmem = new MemPortIo(conf.xprlen)
   val ctl  = Flipped(new CtlToDatIo())
   val dat  = new DatToCtlIo()
}

class DatPath(implicit val conf: SodorConfiguration) extends Module
{
   val io = IO(new DpathIo())
   io := DontCare

   //**********************************
   // Pipeline State Registers

   // Instruction Fetch State
   val if_reg_pc             = RegInit(START_ADDR)

   // Instruction Decode State
   val dec_reg_valid         = RegInit(false.B)
   val dec_reg_inst          = RegInit(BUBBLE)
   val dec_reg_pc            = RegInit(0.asUInt(conf.xprlen.W))

   // Execute State
   val exe_reg_valid         = RegInit(false.B)
   val exe_reg_inst          = RegInit(BUBBLE)
   val exe_reg_pc            = RegInit(0.asUInt(conf.xprlen.W))
   val exe_reg_wbaddr        = Reg(UInt(5.W))
   val exe_reg_rs1_addr      = Reg(UInt(5.W))
   val exe_reg_rs2_addr      = Reg(UInt(5.W))
   val exe_reg_op1_data      = Reg(UInt(conf.xprlen.W))
   val exe_reg_op2_data      = Reg(UInt(conf.xprlen.W))
   val exe_reg_rs2_data      = Reg(UInt(conf.xprlen.W))
   val exe_reg_ctrl_br_type  = RegInit(BR_N)
   val exe_reg_ctrl_op2_sel  = Reg(UInt())
   val exe_reg_ctrl_alu_fun  = Reg(UInt())
   val exe_reg_ctrl_wb_sel   = Reg(UInt())
   val exe_reg_ctrl_rf_wen   = RegInit(false.B)
   val exe_reg_ctrl_mem_val  = RegInit(false.B)
   val exe_reg_ctrl_mem_fcn  = RegInit(M_X)
   val exe_reg_ctrl_mem_typ  = RegInit(MT_X)
   val exe_reg_ctrl_csr_cmd  = RegInit(CSR.N)

   // Memory State
   val mem_reg_valid         = RegInit(false.B)
   val mem_reg_pc            = Reg(UInt(conf.xprlen.W))
   val mem_reg_inst          = Reg(UInt(conf.xprlen.W))
   val mem_reg_alu_out       = Reg(Bits())
   val mem_reg_wbaddr        = Reg(UInt())
   val mem_reg_rs1_addr      = Reg(UInt())
   val mem_reg_rs2_addr      = Reg(UInt())
   val mem_reg_op1_data      = Reg(UInt(conf.xprlen.W))
   val mem_reg_op2_data      = Reg(UInt(conf.xprlen.W))
   val mem_reg_rs2_data      = Reg(UInt(conf.xprlen.W))
   val mem_reg_ctrl_rf_wen   = RegInit(false.B)
   val mem_reg_ctrl_mem_val  = RegInit(false.B)
   val mem_reg_ctrl_mem_fcn  = RegInit(M_X)
   val mem_reg_ctrl_mem_typ  = RegInit(MT_X)
   val mem_reg_ctrl_wb_sel   = Reg(UInt())
   val mem_reg_ctrl_csr_cmd  = RegInit(CSR.N)

   // Writeback State
   val wb_reg_valid          = RegInit(false.B)
   val wb_reg_wbaddr         = Reg(UInt())
   val wb_reg_wbdata         = Reg(UInt(conf.xprlen.W))
   val wb_reg_ctrl_rf_wen    = RegInit(false.B)


   //**********************************
   // Performance Counters (non-intrusive)
   val perf_cycle_count = RegInit(0.U(32.W))
   val perf_inst_count  = RegInit(0.U(32.W))
   val perf_stall_count = RegInit(0.U(32.W))

   perf_cycle_count := perf_cycle_count + 1.U

   when (wb_reg_valid) {
      perf_inst_count := perf_inst_count + 1.U
   }

   when (io.ctl.dec_stall || io.ctl.full_stall) {
      perf_stall_count := perf_stall_count + 1.U
   }

   when (perf_cycle_count % 1000.U === 999.U) {
      printf("PERFORMANCE: Cycles=%d Instructions=%d Stalls=%d\n",
         perf_cycle_count + 1.U, perf_inst_count, perf_stall_count + 1.U)
   }


   //**********************************
   // Instruction Fetch Stage
   val exe_brjmp_target    = Wire(UInt(32.W))
   val exe_jump_reg_target = Wire(UInt(32.W))
   val exception_target    = Wire(UInt(32.W))

   val if_stage = Module(new IFStage())
   if_stage.io.in.pc := if_reg_pc
   if_stage.io.in.pc_sel := io.ctl.exe_pc_sel
   if_stage.io.in.brjmp_target := exe_brjmp_target
   if_stage.io.in.jump_reg_target := exe_jump_reg_target
   if_stage.io.in.exception_target := exception_target
   if_stage.io.in.fencei := io.ctl.fencei
   if_stage.io.in.dec_stall := io.ctl.dec_stall
   if_stage.io.in.full_stall := io.ctl.full_stall
   if_stage.io.in.pipeline_kill := io.ctl.pipeline_kill

   val if_pc_next = if_stage.io.out.pc_next
   val if_pc_plus4 = if_stage.io.out.pc_plus4

   when ((!io.ctl.dec_stall && !io.ctl.full_stall) || io.ctl.pipeline_kill)
   {
      if_reg_pc := if_pc_next
   }

   // Instruction Memory
   io.imem.req.bits.addr := if_reg_pc
   val if_inst = io.imem.resp.bits.data

   when (io.ctl.pipeline_kill)
   {
      dec_reg_valid := false.B
      dec_reg_inst := BUBBLE
   }
   .elsewhen (!io.ctl.dec_stall && !io.ctl.full_stall)
   {
      when (io.ctl.if_kill)
      {
         dec_reg_valid := false.B
         dec_reg_inst := BUBBLE
      }
      .otherwise
      {
         dec_reg_valid := true.B
         dec_reg_inst := if_inst
      }

      dec_reg_pc := if_reg_pc
   }


   //**********************************
   // Decode Stage
   val regfile = Module(new RegisterFile())
   val rf_rs1_data = regfile.io.rs1_data
   val rf_rs2_data = regfile.io.rs2_data
   regfile.io.waddr := wb_reg_wbaddr
   regfile.io.wdata := wb_reg_wbdata
   regfile.io.wen   := wb_reg_ctrl_rf_wen

   //// DebugModule
   regfile.io.dm_addr := io.ddpath.addr
   io.ddpath.rdata := regfile.io.dm_rdata
   regfile.io.dm_en := io.ddpath.validreq
   regfile.io.dm_wdata := io.ddpath.wdata
   ///

   val exe_alu_out  = Wire(UInt(conf.xprlen.W))
   val mem_wbdata   = Wire(UInt(conf.xprlen.W))

   val id_stage = Module(new IDStage())
   id_stage.io.in.inst := dec_reg_inst
   id_stage.io.in.pc := dec_reg_pc
   id_stage.io.in.op1_sel := io.ctl.op1_sel
   id_stage.io.in.op2_sel := io.ctl.op2_sel
   id_stage.io.in.exe_wbaddr := exe_reg_wbaddr
   id_stage.io.in.exe_rf_wen := exe_reg_ctrl_rf_wen
   id_stage.io.in.exe_alu_out := exe_alu_out
   id_stage.io.in.mem_wbaddr := mem_reg_wbaddr
   id_stage.io.in.mem_rf_wen := mem_reg_ctrl_rf_wen
   id_stage.io.in.mem_wbdata := mem_wbdata
   id_stage.io.in.wb_wbaddr := wb_reg_wbaddr
   id_stage.io.in.wb_rf_wen := wb_reg_ctrl_rf_wen
   id_stage.io.in.wb_wbdata := wb_reg_wbdata
   id_stage.io.in.rf_rs1_data := rf_rs1_data
   id_stage.io.in.rf_rs2_data := rf_rs2_data

   val dec_rs1_addr = id_stage.io.out.rs1_addr
   val dec_rs2_addr = id_stage.io.out.rs2_addr
   val dec_wbaddr   = id_stage.io.out.wbaddr
   val dec_op1_data = id_stage.io.out.op1_data
   val dec_op2_data = id_stage.io.out.op2_data
   val dec_rs2_data = id_stage.io.out.rs2_data

   regfile.io.rs1_addr := dec_rs1_addr
   regfile.io.rs2_addr := dec_rs2_addr

   when ((io.ctl.dec_stall && !io.ctl.full_stall) || io.ctl.pipeline_kill)
   {
      // (kill exe stage)
      // insert NOP (bubble) into Execute stage on front-end stall (e.g., hazard clearing)
      exe_reg_valid         := false.B
      exe_reg_inst          := BUBBLE
      exe_reg_wbaddr        := 0.U
      exe_reg_ctrl_rf_wen   := false.B
      exe_reg_ctrl_mem_val  := false.B
      exe_reg_ctrl_mem_fcn  := M_X
      exe_reg_ctrl_csr_cmd  := CSR.N
      exe_reg_ctrl_br_type  := BR_N
   }
   .elsewhen(!io.ctl.dec_stall && !io.ctl.full_stall)
   {
      // no stalling...
      exe_reg_pc            := dec_reg_pc
      exe_reg_rs1_addr      := dec_rs1_addr
      exe_reg_rs2_addr      := dec_rs2_addr
      exe_reg_op1_data      := dec_op1_data
      exe_reg_op2_data      := dec_op2_data
      exe_reg_rs2_data      := dec_rs2_data
      exe_reg_ctrl_op2_sel  := io.ctl.op2_sel
      exe_reg_ctrl_alu_fun  := io.ctl.alu_fun
      exe_reg_ctrl_wb_sel   := io.ctl.wb_sel

      when (io.ctl.dec_kill)
      {
         exe_reg_valid         := false.B
         exe_reg_inst          := BUBBLE
         exe_reg_wbaddr        := 0.U
         exe_reg_ctrl_rf_wen   := false.B
         exe_reg_ctrl_mem_val  := false.B
         exe_reg_ctrl_mem_fcn  := M_X
         exe_reg_ctrl_csr_cmd  := CSR.N
         exe_reg_ctrl_br_type  := BR_N
      }
      .otherwise
      {
         exe_reg_valid         := dec_reg_valid
         exe_reg_inst          := dec_reg_inst
         exe_reg_wbaddr        := dec_wbaddr
         exe_reg_ctrl_rf_wen   := io.ctl.rf_wen
         exe_reg_ctrl_mem_val  := io.ctl.mem_val
         exe_reg_ctrl_mem_fcn  := io.ctl.mem_fcn
         exe_reg_ctrl_mem_typ  := io.ctl.mem_typ
         exe_reg_ctrl_csr_cmd  := io.ctl.csr_cmd
         exe_reg_ctrl_br_type  := io.ctl.br_type
      }
   }

   //**********************************
   // Execute Stage

   val ex_stage = Module(new EXStage())
   ex_stage.io.in.pc := exe_reg_pc
   ex_stage.io.in.inst := exe_reg_inst
   ex_stage.io.in.op1_data := exe_reg_op1_data
   ex_stage.io.in.op2_data := exe_reg_op2_data
   ex_stage.io.in.alu_fun := exe_reg_ctrl_alu_fun
   ex_stage.io.in.wb_sel := exe_reg_ctrl_wb_sel

   exe_alu_out := ex_stage.io.out.alu_out
   val exe_adder_out = ex_stage.io.out.adder_out
   exe_brjmp_target := ex_stage.io.out.brjmp_target
   exe_jump_reg_target := ex_stage.io.out.jump_reg_target
   val exe_pc_plus4 = ex_stage.io.out.pc_plus4

   when (io.ctl.pipeline_kill)
   {
      mem_reg_valid         := false.B
      mem_reg_inst          := BUBBLE
      mem_reg_ctrl_rf_wen   := false.B
      mem_reg_ctrl_mem_val  := false.B
      mem_reg_ctrl_csr_cmd  := false.B
   }
   .elsewhen (!io.ctl.full_stall)
   {
      mem_reg_valid         := exe_reg_valid
      mem_reg_pc            := exe_reg_pc
      mem_reg_inst          := exe_reg_inst
      mem_reg_alu_out       := Mux((exe_reg_ctrl_wb_sel === WB_PC4), exe_pc_plus4, exe_alu_out)
      mem_reg_wbaddr        := exe_reg_wbaddr
      mem_reg_rs1_addr      := exe_reg_rs1_addr
      mem_reg_rs2_addr      := exe_reg_rs2_addr
      mem_reg_op1_data      := exe_reg_op1_data
      mem_reg_op2_data      := exe_reg_op2_data
      mem_reg_rs2_data      := exe_reg_rs2_data
      mem_reg_ctrl_rf_wen   := exe_reg_ctrl_rf_wen
      mem_reg_ctrl_mem_val  := exe_reg_ctrl_mem_val
      mem_reg_ctrl_mem_fcn  := exe_reg_ctrl_mem_fcn
      mem_reg_ctrl_mem_typ  := exe_reg_ctrl_mem_typ
      mem_reg_ctrl_wb_sel   := exe_reg_ctrl_wb_sel
      mem_reg_ctrl_csr_cmd  := exe_reg_ctrl_csr_cmd
   }

   //**********************************
   // Memory Stage

   // Control Status Registers
   // The CSRFile can redirect the PC so it's easiest to put this in Execute for now.
   val csr = Module(new CSRFile())
   csr.io := DontCare
   csr.io.decode.csr  := mem_reg_inst(CSR_ADDR_MSB,CSR_ADDR_LSB)
   csr.io.rw.wdata := mem_reg_alu_out
   csr.io.rw.cmd   := mem_reg_ctrl_csr_cmd

   csr.io.retire    := wb_reg_valid
   csr.io.exception := io.ctl.mem_exception
   csr.io.pc        := mem_reg_pc
   exception_target := csr.io.evec

   io.dat.csr_eret := csr.io.eret
   // TODO replay? stall?

   // Add your own uarch counters here!
   csr.io.counters.foreach(_.inc := false.B)

   val mem_stage = Module(new MEMStage())
   mem_stage.io.in.pc := mem_reg_pc
   mem_stage.io.in.inst := mem_reg_inst
   mem_stage.io.in.alu_out := mem_reg_alu_out
   mem_stage.io.in.rs2_data := mem_reg_rs2_data
   mem_stage.io.in.wbaddr := mem_reg_wbaddr
   mem_stage.io.in.rs1_addr := mem_reg_rs1_addr
   mem_stage.io.in.rs2_addr := mem_reg_rs2_addr
   mem_stage.io.in.op1_data := mem_reg_op1_data
   mem_stage.io.in.op2_data := mem_reg_op2_data
   mem_stage.io.in.ctrl_rf_wen := mem_reg_ctrl_rf_wen
   mem_stage.io.in.ctrl_mem_val := mem_reg_ctrl_mem_val
   mem_stage.io.in.ctrl_mem_fcn := mem_reg_ctrl_mem_fcn
   mem_stage.io.in.ctrl_mem_typ := mem_reg_ctrl_mem_typ
   mem_stage.io.in.ctrl_wb_sel := mem_reg_ctrl_wb_sel
   mem_stage.io.in.ctrl_csr_cmd := mem_reg_ctrl_csr_cmd
   mem_stage.io.in.dmem_rdata := io.dmem.resp.bits.data
   mem_stage.io.in.csr_rdata := csr.io.rw.rdata

   mem_wbdata := mem_stage.io.out.wbdata


   //**********************************
   // Writeback Stage

   val wb_stage = Module(new WBStage())
   wb_stage.io.in.wbaddr := mem_reg_wbaddr
   wb_stage.io.in.wbdata := mem_wbdata
   wb_stage.io.in.rf_wen := Mux(io.ctl.mem_exception, false.B, mem_reg_ctrl_rf_wen)

   when (!io.ctl.full_stall)
   {
      wb_reg_valid         := mem_reg_valid && !io.ctl.mem_exception
      wb_reg_wbaddr        := wb_stage.io.out.wbaddr
      wb_reg_wbdata        := wb_stage.io.out.wbdata
      wb_reg_ctrl_rf_wen   := wb_stage.io.out.rf_wen
   }
   .otherwise
   {
      wb_reg_valid         := false.B
      wb_reg_ctrl_rf_wen   := false.B
   }


   //**********************************
   // External Signals

   // datapath to controlpath outputs
   io.dat.dec_inst   := dec_reg_inst
   io.dat.exe_br_eq  := (exe_reg_op1_data === exe_reg_rs2_data)
   io.dat.exe_br_lt  := (exe_reg_op1_data.asSInt() < exe_reg_rs2_data.asSInt())
   io.dat.exe_br_ltu := (exe_reg_op1_data.asUInt() < exe_reg_rs2_data.asUInt())
   io.dat.exe_br_type:= exe_reg_ctrl_br_type

   io.dat.mem_ctrl_dmem_val := mem_reg_ctrl_mem_val

   // datapath to data memory outputs
   io.dmem.req.valid     := mem_reg_ctrl_mem_val
   io.dmem.req.bits.addr := mem_reg_alu_out.asUInt()
   io.dmem.req.bits.fcn  := mem_reg_ctrl_mem_fcn
   io.dmem.req.bits.typ  := mem_reg_ctrl_mem_typ
   io.dmem.req.bits.data := mem_reg_rs2_data

   val wb_reg_inst = RegNext(mem_reg_inst)

   printf("Cyc= %d [%d] pc=[%x] W[r%d=%x][%d] Op1=[r%d][%x] Op2=[r%d][%x] inst=[%x] %c%c%c DASM(%x)\n",
      csr.io.time(31,0),
      csr.io.retire,
      RegNext(mem_reg_pc),
      wb_reg_wbaddr,
      wb_reg_wbdata,
      wb_reg_ctrl_rf_wen,
      RegNext(mem_reg_rs1_addr),
      RegNext(mem_reg_op1_data),
      RegNext(mem_reg_rs2_addr),
      RegNext(mem_reg_op2_data),
      wb_reg_inst,
      MuxCase(Str(" "), Seq(
         io.ctl.pipeline_kill -> Str("K"),
         io.ctl.full_stall -> Str("F"),
         io.ctl.dec_stall -> Str("S"))),
      MuxLookup(io.ctl.exe_pc_sel, Str("?"), Seq(
         PC_BRJMP -> Str("B"),
         PC_JALR -> Str("R"),
         PC_EXC -> Str("E"),
         PC_4 -> Str(" "))),
      Mux(csr.io.exception, Str("X"), Str(" ")),
      wb_reg_inst)
}


}
