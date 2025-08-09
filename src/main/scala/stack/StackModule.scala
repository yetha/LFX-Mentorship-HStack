package stack

import chisel3.stage.ChiselStage
import java.nio.file.Paths

// My code starts here

import chisel3._
import chisel3.util._


class InsDec(dataWidth : Int) extends Module {
  val io = IO(new Bundle {
    val ins = Input(UInt(32.W))
    val push = Output(Bool())
    val pop = Output(Bool())
    val peek = Output(Bool())
    val imm = Output(UInt(dataWidth.W))
  })
  
  io.push := 0.B
  io.pop := 0.B
  io.peek := 0.B
  io.imm := 0.U
  
  switch (io.ins(6, 0)) {
    is ("b0100111".U) {
      io.push := 1.B
      io.imm := io.ins(31, 7)
    }
    is ("b1000011".U) {
      io.pop := 1.B
    }
    is ("b1000000".U) {
      io.peek := 1.B
    }
  }

}


class StackModule(dataWidth : Int, len : Int) extends Module {
  val io = IO(new Bundle {
    val in = Input(UInt(32.W))
    val out = Output(UInt(dataWidth.W))
    val underflow = Output(Bool())
    val overflow = Output(Bool())
    val isEmpty = Output(Bool())
    val isFull = Output(Bool())
    val popped = Output(Bool())
    val peeked = Output(Bool())
  })
  
  val stack = RegInit(VecInit(Seq.fill(len)(0.U(dataWidth.W))))
  val stackPointer = RegInit(0.U(unsignedBitLength(len).W))
  val stackLength = RegInit(len.U(unsignedBitLength(len).W))
  val empty = WireDefault(1.B)
  val full = WireDefault(0.B)
  val emptyReg = RegInit(1.B)
  val fullReg = RegInit(0.B)
  
  class ins extends Bundle {
    val push = Bool()
    val pop = Bool()
    val peek = Bool()
    val imm = UInt(dataWidth.W)
  }
  
  val d = Wire(new ins())
  val dec = Module(new InsDec(dataWidth))
  
  dec.io.ins := io.in
  d.push := dec.io.push
  d.pop := dec.io.pop
  d.peek := dec.io.peek
  d.imm := dec.io.imm
  
  empty := (stackPointer === 0.U)
  full := (stackPointer === stackLength)
  fullReg := full
  emptyReg := empty
  
  io.isEmpty := empty
  io.isFull := full
  io.peeked := 0.B
  io.popped := 0.B
  io.underflow := 0.B
  io.overflow := 0.B
  io.out := 0.U(dataWidth.W)
  
  when(d.push) {
    when (~full) {
      stack(stackPointer) := d.imm
      stackPointer := stackPointer + 1.U
    }
    when (fullReg) {
      io.overflow := 1.B
    }
  }
  when(d.pop) {
    when (~empty) {
      stackPointer := stackPointer - 1.U
    }
    when (emptyReg) {
      io.underflow := 1.B
    } .otherwise {
        io.out := stack(stackPointer)
        io.popped := 1.B
      }
  }
  when(d.peek) {
    when (~empty) {
      io.out := stack(stackPointer - 1.U)
      io.peeked := 1.B
    }
    when (emptyReg) {
      io.underflow := 1.B
    }
  }
}

// My code ends here

object SVGen extends App {
  val out = Paths.get(
    "out",
    this.getClass
      .getName
      .stripSuffix("$")
  ).toString
  new ChiselStage().emitSystemVerilog(
    new StackModule(args(0).toInt, args(1).toInt),
    Array("--target-dir", out),
  )
}
