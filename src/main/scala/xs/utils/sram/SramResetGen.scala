package xs.utils.sram

import chisel3._
import chisel3.util._

class SramResetGen(
  set: Int,
  interval: Int = 1,
  val resetDelay: Int = 10,
  extraReset: Boolean = false
) extends Module {
  private val setBits = log2Ceil(set)
  val io = IO(new Bundle {
    val resetState = Output(Bool())
    val waddr = Output(UInt(setBits.W))
    val wen = Output(Bool())
    val extraRst = Option.when(extraReset)(Input(Bool()))
  })
  private val resetCounter = RegInit((set - 1).U(setBits.W))
  private val resetState = RegInit(true.B)
  private val resetVal = ((0x1L << resetDelay) - 1).U(resetDelay.W)
  private val resetHold = RegInit(resetVal)
  private val effectivePostResetDelay = (resetDelay - 2).max(0)
  private val postResetHoldWidth = log2Ceil(effectivePostResetDelay + 1).max(1)
  private val postResetHold = RegInit(0.U(postResetHoldWidth.W))
  private val intervalCounter = RegInit(0.U(log2Ceil(interval + 1).W))
  private val extraRst = io.extraRst.getOrElse(false.B)

  when(extraRst) {
    resetHold := resetVal
  }.otherwise {
    resetHold := Cat(0.U(1.W), resetHold(resetDelay - 1, 1))
  }

  when(extraRst) {
    intervalCounter := 0.U
  }.elsewhen(io.wen) {
    intervalCounter := (interval - 1).U
  }.elsewhen(intervalCounter.orR) {
    intervalCounter := intervalCounter - 1.U
  }

  when(extraRst) {
    resetCounter := (set - 1).U(setBits.W)
    resetState := true.B
    postResetHold := 0.U
  }.elsewhen(io.wen) {
    resetCounter := Mux(resetCounter === 0.U, 0.U, resetCounter - 1.U)
    resetState := io.waddr =/= 0.U
    when(io.waddr === 0.U) {
      postResetHold := effectivePostResetDelay.U(postResetHoldWidth.W)
    }
  }.elsewhen(postResetHold.orR) {
    postResetHold := postResetHold - 1.U
  }

  io.wen := resetState && !resetHold(0) && intervalCounter === 0.U
  private val resetStateWithPostHold = resetState || postResetHold.orR
  if(interval > 1) {
    io.waddr := RegEnable(resetCounter, io.wen || resetHold(0))
    io.resetState := RegNext(resetStateWithPostHold || intervalCounter.orR)
  } else {
    io.waddr := resetCounter
    io.resetState := resetStateWithPostHold
  }
}
