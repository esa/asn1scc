// Prints every row of 074_messages.txt (type|message|result) with the result of the Scala decoder; an exception is an error of the test.
import asn1src._
import asn1scala._

def u(x: Any): String = x match
   case b: Byte => (b & 0xFF).toString
   case l: Long => java.lang.Long.toUnsignedString(l)
   case o => o.toString
def hexN(v: Any, n: Int): String = { val w = v.asInstanceOf[asn1scala.Vector[Any]]; (0 until n).map(i => "%02X".format(w(i))).mkString }
def hexS(v: Any): String = v.asInstanceOf[asn1scala.Vector[Any]].underlying.takeWhile(_ != 0.toByte).map("%02X".format(_)).mkString
def realS(d: Double): String = if d.isNaN then "nan" else "%016X".format(java.lang.Double.doubleToRawLongBits(d))

@main def wireTest(messages: String, out: String): Unit =
   val w = java.io.PrintWriter(out)
   for l <- scala.io.Source.fromFile(messages).getLines() do
      if l.startsWith("#") then w.println(l)
      else
         val f = l.split("\\|")
         val b = f(1).grouped(2).filter(_.nonEmpty).map(Integer.parseInt(_, 16).toByte).toArray
         w.println(f(0) + "|" + f(1) + "|" + decode(f(0), b))
   w.close()

def row[T](r: EitherMut[ErrorCode, T], c: Codec)(show: T => String): String = r match
   case RightMut(v) => show(v) + " @" + c.bitStream.bitIndex
   case LeftMut(_) => "REFUSED"

// The same, and the value is encoded and decoded again: the Scala encoder (the rows are messages of C).
def rowU[T](r: EitherMut[ErrorCode, T], c: Codec, enc: (T, UPER) => Any, dec: UPER => EitherMut[ErrorCode, T])(show: T => String): String =
   row(r, c)(v =>
      val e = initUPERCodec(100)
      enc(v, e)
      val d = initUPERCodec(100)
      System.arraycopy(e.base.bitStream.buf, 0, d.base.bitStream.buf, 0, 100)
      val again = row(dec(d), d.base)(show).takeWhile(_ != ' ')
      if again == show(v) then show(v) else show(v) + " encoded and decoded again: " + again)
def rowA[T](r: EitherMut[ErrorCode, T], c: Codec, enc: (T, ACN) => Any, dec: ACN => EitherMut[ErrorCode, T])(show: T => String): String =
   row(r, c)(v =>
      val e = initACNCodec(100)
      enc(v, e)
      val d = initACNCodec(100)
      System.arraycopy(e.base.bitStream.buf, 0, d.base.bitStream.buf, 0, 100)
      val again = row(dec(d), d.base)(show).takeWhile(_ != ' ')
      if again == show(v) then show(v) else show(v) + " encoded and decoded again: " + again)

def decode(t: String, b: Array[Byte]): String =
      val a = initACNCodec(b.length)
      val u_ = initUPERCodec(b.length)
      System.arraycopy(b, 0, a.base.bitStream.buf, 0, b.length)
      System.arraycopy(b, 0, u_.base.bitStream.buf, 0, b.length)
      t match
         case "AscU" => row(AscU_ACN_Decode(a), a.base)(v => u(v))
         case "AscUU" => row(AscUU_Decode(u_), u_.base)(v => u(v))
         case "AscS" => row(AscS_ACN_Decode(a), a.base)(v => v.toString)
         case "AscNtS" => rowA(AscNtS_ACN_Decode(a), a.base, AscNtS_ACN_Encode(_, _, true), AscNtS_ACN_Decode(_))(v => v.toString)
         case "Bcd" => row(Bcd_ACN_Decode(a), a.base)(v => u(v))
         case "BcdNtM" => rowA(BcdNtM_ACN_Decode(a), a.base, BcdNtM_ACN_Encode(_, _, true), BcdNtM_ACN_Decode(_))(v => u(v))
         case "AscM" => rowA(AscM_ACN_Decode(a), a.base, AscM_ACN_Encode(_, _, true), AscM_ACN_Decode(_))(v => u(v))
         case "StrExt7" => row(StrExt7_ACN_Decode(a), a.base)(v => hexS(v.s) + "," + u(v.t))
         case "StrNt" => rowA(StrNt_ACN_Decode(a), a.base, StrNt_ACN_Encode(_, _, true), StrNt_ACN_Decode(_))(v => hexS(v.s) + "," + u(v.t))
         case "StrNt2" => rowA(StrNt2_ACN_Decode(a), a.base, StrNt2_ACN_Encode(_, _, true), StrNt2_ACN_Decode(_))(v => hexS(v.s) + "," + u(v.t))
         case "OctExt" => row(OctExt_ACN_Decode(a), a.base)(v => hexN(v.v.arr, v.v.nCount.toInt) + "," + u(v.t))
         case "OctU" => row(OctU_Decode(u_), u_.base)(v => hexN(v.arr, v.nCount.toInt))
         case "Oct" => row(Oct_ACN_Decode(a), a.base)(v => hexN(v.arr, v.nCount.toInt))
         case "OctFU" => row(OctFU_Decode(u_), u_.base)(v => hexN(v.arr, 3))
         case "OctF" => row(OctF_ACN_Decode(a), a.base)(v => hexN(v.arr, 3))
         case "BitU" => row(BitU_Decode(u_), u_.base)(v => hexN(v.arr, (v.nCount.toInt+7)/8) + "/" + v.nCount)
         case "Bit" => row(Bit_ACN_Decode(a), a.base)(v => hexN(v.arr, (v.nCount.toInt+7)/8) + "/" + v.nCount)
         case "SmallU" => row(SmallU_Decode(u_), u_.base)(v => u(v))
         case "Small" => row(Small_ACN_Decode(a), a.base)(v => u(v))
         case "NegU" => row(NegU_Decode(u_), u_.base)(v => v.toString)
         case "Neg" => rowA(Neg_ACN_Decode(a), a.base, Neg_ACN_Encode(_, _, true), Neg_ACN_Decode(_))(v => v.toString)
         case "Int16" => row(Int16_ACN_Decode(a), a.base)(v => u(v))
         case "Int32S" => row(Int32S_ACN_Decode(a), a.base)(v => v.toString)
         case "Int12" => row(Int12_ACN_Decode(a), a.base)(v => u(v))
         case "UncU" => row(UncU_Decode(u_), u_.base)(v => v.toString)
         case "Unc" => rowA(Unc_ACN_Decode(a), a.base, Unc_ACN_Encode(_, _, true), Unc_ACN_Decode(_))(v => v.toString)
         case "RlU" => rowU(RlU_Decode(u_), u_.base, RlU_Encode(_, _, true), RlU_Decode(_))(v => realS(v))
         case "Rl" => rowA(Rl_ACN_Decode(a), a.base, Rl_ACN_Encode(_, _, true), Rl_ACN_Decode(_))(v => realS(v))
         case "RlB32" => rowA(RlB32_ACN_Decode(a), a.base, RlB32_ACN_Encode(_, _, true), RlB32_ACN_Decode(_))(v => realS(v))
         case "RlL32" => rowA(RlL32_ACN_Decode(a), a.base, RlL32_ACN_Encode(_, _, true), RlL32_ACN_Decode(_))(v => realS(v))
         case "RlL64" => rowA(RlL64_ACN_Decode(a), a.base, RlL64_ACN_Encode(_, _, true), RlL64_ACN_Decode(_))(v => realS(v))
         case "BlUU" => row(BlUU_Decode(u_), u_.base)(v => (if v then "1" else "0"))
         case "BlU" => row(BlU_ACN_Decode(a), a.base)(v => (if v then "1" else "0"))
         case "BlT" => row(BlT_ACN_Decode(a), a.base)(v => (if v then "1" else "0"))
         case "BlTF12" => rowA(BlTF12_ACN_Decode(a), a.base, BlTF12_ACN_Encode(_, _, true), BlTF12_ACN_Decode(_))(v => (if v then "1" else "0"))
         case "AscSM" => rowA(AscSM_ACN_Decode(a), a.base, AscSM_ACN_Encode(_, _, true), AscSM_ACN_Decode(_))(v => v.toString)
         case "BlTF" => rowA(BlTF_ACN_Decode(a), a.base, BlTF_ACN_Encode(_, _, true), BlTF_ACN_Decode(_))(v => (if v then "1" else "0"))
         case "NlP" => row(NlP_ACN_Decode(a), a.base)(v => u(v.t))
         case "EnU" => row(EnU_Decode(u_), u_.base)(v => v.toString.split("_").last match { case "red" => "0" case "green" => "1" case "blue" => "2" case x => x })
         case "En" => row(En_ACN_Decode(a), a.base)(v => v.toString.split("_").last match { case "red" => "0" case "green" => "1" case "blue" => "2" case x => x })
         case "EnV" => row(EnV_ACN_Decode(a), a.base)(v => v.toString.split("_").last match { case "red" => "1" case "green" => "5" case "blue" => "9" case x => x })
         case "ChU" => row(ChU_Decode(u_), u_.base)(v => (v match { case ChU.ChU_x_PRESENT(w) => "x="+u(w) case ChU.ChU_y_PRESENT(w) => "y="+(if w then "1" else "0") case ChU.ChU_z_PRESENT(w) => "z="+u(w) }))
         case "Ch" => row(Ch_ACN_Decode(a), a.base)(v => (v match { case Ch.Ch_x_PRESENT(w) => "x="+u(w) case Ch.Ch_y_PRESENT(w) => "y="+(if w then "1" else "0") case Ch.Ch_z_PRESENT(w) => "z="+u(w) }))
         case "OptUU" => row(OptUU_Decode(u_), u_.base)(v => (v.x match { case SomeMut(w) => u(w) case NoneMut() => "-" }) + "," + u(v.t))
         case "OptU" => row(OptU_ACN_Decode(a), a.base)(v => (v.x match { case SomeMut(w) => u(w) case NoneMut() => "-" }) + "," + u(v.t))
         case "SqAllU" => row(SqAllU_Decode(u_), u_.base)(v => u(v.a) + "/" + v.b.nCount + "/" + (v.c match { case Ch2U.Ch2U_x_PRESENT(_) => "0" case Ch2U.Ch2U_y_PRESENT(_) => "1" case Ch2U.Ch2U_z_PRESENT(_) => "2" }) + "/" + (v.e match { case En2U.En2U_red => "0" case En2U.En2U_green => "1" case En2U.En2U_blue => "2"}))
         case "SqAll" => row(SqAll_ACN_Decode(a), a.base)(v => u(v.a) + "/" + v.b.nCount + "/" + (v.c match { case Ch2A.Ch2A_x_PRESENT(_) => "0" case Ch2A.Ch2A_y_PRESENT(_) => "1" case Ch2A.Ch2A_z_PRESENT(_) => "2" }) + "/" + (v.e match { case En2A.En2A_red => "0" case En2A.En2A_green => "1" case En2A.En2A_blue => "2"}))
         case "LstRU" => row(LstRU_Decode(u_), u_.base)(v => (0 until v.nCount.toInt).map(i => "%02X".format(v.arr(i).toRaw)).mkString)
         case "LstR" => row(LstR_ACN_Decode(a), a.base)(v => (0 until v.nCount.toInt).map(i => "%02X".format(v.arr(i).toRaw)).mkString)
         case "LstRE" => row(LstRE_ACN_Decode(a), a.base)(v => (0 until v.v.nCount.toInt).map(i => "%02X".format(v.v.arr(i).toRaw)).mkString + "," + u(v.t))
         case "StrTU" => row(StrTU_Decode(u_), u_.base)(v => hexS(v))
         case "StrT" => row(StrT_ACN_Decode(a), a.base)(v => hexS(v))
         case "StrTA" => row(StrTA_ACN_Decode(a), a.base)(v => hexS(v))
         case "StrRN" => row(StrRN_ACN_Decode(a), a.base)(v => hexS(v.s) + "," + u(v.t))
         case "StrRUU" => row(StrRUU_Decode(u_), u_.base)(v => hexS(v.s) + "," + u(v.t))
         case "StrRU" => row(StrRU_ACN_Decode(a), a.base)(v => hexS(v.s) + "," + u(v.t))
         case "StrRFU" => row(StrRFU_Decode(u_), u_.base)(v => hexS(v.s) + "," + u(v.t))
         case "StrRF" => row(StrRF_ACN_Decode(a), a.base)(v => hexS(v.s) + "," + u(v.t))
         case "ChPR" => row(ChPR_ACN_Decode(a), a.base)(v => (v.c match { case CcChPR.CcChPR_x_PRESENT(w) => "x="+u(w) case CcChPR.CcChPR_y_PRESENT(w) => "y="+(if w then "1" else "0") case CcChPR.CcChPR_z_PRESENT(w) => "z="+u(w) }))
         case "VarP" => row(VarP_ACN_Decode(a), a.base)(v => u(v.v) + "," + u(v.t))
         case "NlU" => row(NlU_ACN_Decode(a), a.base)(v => u(v.a))
