package xs.utils.queue

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._

class ResizeCircularQueuePtr[T <: ResizeCircularQueuePtr[T]](val entries: Int) extends Bundle {

  def this(f: Parameters => Int)(implicit p: Parameters) = this(f(p))

  val PTR_WIDTH = log2Up(entries)
  val flag = Bool()
  val value = UInt(PTR_WIDTH.W)
  val psize = Valid(UInt((PTR_WIDTH + 1).W))

  override def toPrintable: Printable = {
    p"$flag:$value"
  }

  private def effectiveSize: UInt = Mux(psize.valid, psize.bits, entries.U)

  final def +(v: UInt): T = {
    val newPtr = Wire(this.asInstanceOf[T].cloneType)
    val size = effectiveSize
    val newVal = value +& v
    val overFlow = newVal >= size
    newPtr.flag := Mux(v === 0.U, flag, overFlow ^ flag)
    newPtr.value := Mux(v === 0.U, value, Mux(overFlow, (newVal - size)(PTR_WIDTH - 1, 0), newVal(PTR_WIDTH - 1, 0)))
    newPtr.psize := psize
    newPtr
  }

  final def -(v: UInt): T = {
    val size = effectiveSize
    val flippedNewPtr = this + (size - v)
    val newPtr = Wire(this.asInstanceOf[T].cloneType)
    newPtr.flag := !flippedNewPtr.flag
    newPtr.value := flippedNewPtr.value
    newPtr.psize := psize
    newPtr
  }

  final def === (thatPtr: T): Bool = {
    this.flag === thatPtr.flag && this.value === thatPtr.value
  }

  final def =/= (thatPtr: T): Bool = {
    !(this === thatPtr)
  }

  final def > (that: T): Bool = {
    val differentFlag = flag ^ that.flag
    val compare = value > that.value
    differentFlag ^ compare
  }

  final def >= (that: T): Bool = {
    this === that || this > that
  }

  final def < (that: T): Bool = {
    val differentFlag = flag ^ that.flag
    val compare = value < that.value
    differentFlag ^ compare
  }

  final def <= (that: T): Bool = {
    this === that || this < that
  }

  def toOH: UInt = UIntToOH(value, entries)

  def resize(v: UInt, p: UInt): T = {
    val newPtr = Wire(this.asInstanceOf[T].cloneType)
    newPtr.flag := false.B
    newPtr.value := v
    newPtr.psize.valid := true.B
    newPtr.psize.bits := p
    newPtr
  }
}

trait HasResizeCircularQueuePtrHelper {

  def isEmpty[T <: ResizeCircularQueuePtr[T]](enqPtr: T, deqPtr: T): Bool = {
    enqPtr === deqPtr
  }

  def isFull[T <: ResizeCircularQueuePtr[T]](enqPtr: T, deqPtr: T): Bool = {
    (enqPtr.flag =/= deqPtr.flag) && (enqPtr.value === deqPtr.value)
  }

  def distanceBetween[T <: ResizeCircularQueuePtr[T]](enqPtr: T, deqPtr: T): UInt = {
    assert(enqPtr.entries == deqPtr.entries)
    val effectiveSize = Mux(enqPtr.psize.valid, enqPtr.psize.bits, enqPtr.entries.U)
    Mux(enqPtr.flag === deqPtr.flag,
      enqPtr.value - deqPtr.value,
      effectiveSize + enqPtr.value - deqPtr.value)
  }

  def isAfter[T <: ResizeCircularQueuePtr[T]](left: T, right: T): Bool = {
    val differentFlag = left.flag ^ right.flag
    val compare = left.value > right.value
    differentFlag ^ compare
  }

  def isBefore[T <: ResizeCircularQueuePtr[T]](left: T, right: T): Bool = {
    val differentFlag = left.flag ^ right.flag
    val compare = left.value < right.value
    differentFlag ^ compare
  }

  def isNotAfter[T <: ResizeCircularQueuePtr[T]](left: T, right: T): Bool = {
    val differentFlag = left.flag ^ right.flag
    val compare = left.value <= right.value
    differentFlag ^ compare
  }

  def isNotBefore[T <: ResizeCircularQueuePtr[T]](left: T, right: T): Bool = {
    val differentFlag = left.flag ^ right.flag
    val compare = left.value >= right.value
    differentFlag ^ compare
  }
}
