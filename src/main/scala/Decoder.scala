import Types.{Bit, Digit, Even, Odd, NoParity, One, Parity, Pixel, Str, Zero}
import scala.collection.immutable

object Decoder {
  // TODO 1.1
  def toBit(s: Char): Bit = s match {
    case '0' => Zero
    case '1' => One
  }

  def toBit(s: Int): Bit = s match {
    case 0 => Zero
    case 1 => One
  }

  // TODO 1.2
  def complement(c: Bit): Bit = c match {
    case Zero => One
    case One => Zero
  }

  // TODO 1.3
  val LStrings: List[String] = List("0001101", "0011001", "0010011", "0111101", "0100011",
    "0110001", "0101111", "0111011", "0110111", "0001011")
  val leftOddList: List[List[Bit]] = LStrings.map(_.map(toBit).toList)
  val rightList: List[List[Bit]] = leftOddList.map(_.map(complement))
  val leftEvenList: List[List[Bit]] = rightList.map(_.reverse)

  // TODO 1.4
  def group[A](l: List[A]): List[List[A]] = l match {
    case Nil => Nil
    case x :: xs =>
      val (preffix, suffix) = xs.span(_ == x)
      (x :: preffix) :: group(suffix)
  }

  // TODO 1.5
  def runLength[A](l: List[A]): List[(Int, A)] = {
    group(l).map(grouped => (grouped.length, grouped.head))
  }

  case class RatioInt(n: Int, d: Int) extends Ordered[RatioInt] {
    require(d != 0, "Denominator cannot be zero")
    private val gcd = BigInt(n).gcd(BigInt(d)).toInt
    val a = n / gcd // numărător
    val b = d / gcd // numitor

    override def toString: String = s"$a/$b"

    override def equals(obj: Any): Boolean = obj match {
      case that: RatioInt => this.a.abs == that.a.abs &&
        this.b.abs == that.b.abs &&
        this.a.sign * this.b.sign == that.a.sign * that.b.sign
      case _ => false
    }

    // TODO 2.1
    def -(other: RatioInt): RatioInt = {
      val new_n = (this.a * other.b) - (this.b * other.a)
      val new_d = this.b * other.b
      RatioInt(new_n, new_d)
    }

    def +(other: RatioInt): RatioInt = {
      val new_n = (this.a * other.b) + (this.b * other.a)
      val new_d = this.b * other.b
      RatioInt(new_n, new_d)
    }

    def *(other: RatioInt): RatioInt = {
      val new_n = this.a * other.a
      val new_d = this.b * other.b
      RatioInt(new_n, new_d)
    }

    def /(other: RatioInt): RatioInt = {
      val new_n = this.a * other.b
      val new_d = this.b * other.a
      RatioInt(new_n, new_d)
    }

    // TODO 2.2
    def compare(other: RatioInt): Int = {
      val this_n = this.a * other.b
      val other_n = this.b * other.a
      val common_d = this.b * other.b
      if (this_n < other_n) -1
      else if (this_n > other_n) 1
      else 0
    }
  }

  // TODO 3.1
  def scaleToOne[A](l: List[(Int, A)]): List[(RatioInt, A)] = {
    val total = l.map(_._1).sum
    l.map { case (count, elem) => (RatioInt(count, total), elem) }
  }

  // TODO 3.2
  def scaledRunLength(l: List[(Int, Bit)]): (Bit, List[RatioInt]) = {
    val total = l.map(_._1).sum
    val scaled = l.map { case (count, elem) => (RatioInt(count, total), elem) }
    (l.head._2, scaled.map(_._1))
  }

  // TODO 3.3
  def toParities(s: Str): List[Parity] =
    s.map {
      case 'L' => Odd
      case 'G' => Even
      case 'R' => NoParity
    }

  // TODO 3.4
  val PStrings: List[String] = List("LLLLLL", "LLGLGG", "LLGGLG", "LLGGGL", "LGLLGG",
    "LGGLLG", "LGGGLL", "LGLGLG", "LGLGGL", "LGGLGL")
  val leftParityList: List[List[Parity]] = PStrings.map(s => toParities(s.toList))

  // TODO 3.5
  type SRL = (Bit, List[RatioInt])
  val leftOddSRL: List[SRL] = leftOddList.map(bits => scaledRunLength(runLength(bits)))
  val leftEvenSRL: List[SRL] = leftEvenList.map(bits => scaledRunLength(runLength(bits)))
  val rightSRL: List[SRL] = rightList.map(bits => scaledRunLength(runLength(bits)))

  // TODO 4.1
  def distance(l1: SRL, l2: SRL): RatioInt = {
    val (bit1, ratio1) = l1
    val (bit2, ratio2) = l2
    val bitCheck = if (bit1 != bit2) RatioInt(100, 1) else RatioInt(0, 1)
    val diffSum = ratio1.zip(ratio2).map {
      case (r1, r2) =>
        val diff = r1 - r2
        RatioInt(diff.a.abs, diff.b)
    }.reduce(_ + _)
    bitCheck + diffSum
  }

  // TODO 4.2
  def bestMatch(SRL_Codes: List[SRL], digitCode: SRL): (RatioInt, Digit) = {
    SRL_Codes.map { ref => (distance(ref, digitCode), SRL_Codes.indexOf(ref))}.min
  }

  // TODO 4.3
  def bestLeft(digitCode: SRL): (Parity, Digit) = {
    val (distOdd, digitOdd) = bestMatch(leftOddSRL, digitCode)
    val (distEven, digitEven) = bestMatch(leftEvenSRL, digitCode)
    if (distOdd < distEven) (Odd, digitOdd)
    else (Even, digitEven)
  }

  // TODO 4.4
  def bestRight(digitCode: SRL): (Parity, Digit) = {
    val (_, digitRight) = bestMatch(rightSRL, digitCode)
    (NoParity, digitRight)
  }

  def chunkWith[A](f: List[A] => (List[A], List[A]))(l: List[A]): List[List[A]] = {
    l match {
      case Nil => Nil
      case _ =>
        val (h, t) = f(l)
        h :: chunkWith(f)(t)
    }
  }

  def chunksOf[A](n: Int)(l: List[A]): List[List[A]] =
    chunkWith((l: List[A]) => l.splitAt(n))(l)

  // TODO 4.5
  def findLast12Digits(rle: List[(Int, Bit)]): List[(Parity, Digit)] = {
    val useful = rle.drop(3).dropRight(3).patch(24, Nil, 5)
    val digitGroup = chunksOf(4)(useful).take(12)
    val leftGroup = digitGroup.take(6).map(g => bestLeft(scaledRunLength(g)))
    val rightGroup = digitGroup.drop(6).map(g => bestRight(scaledRunLength(g)))
    leftGroup ++ rightGroup
  }

  // TODO 4.6
  def firstDigit(l: List[(Parity, Digit)]): Option[Digit] = {
    val parities = l.take(6).map(_._1)
    leftParityList.zipWithIndex.find { case (expected, _) =>
      expected == parities
    }.map(_._2)
  }

  // TODO 4.7
  def checkDigit(l: List[Digit]): Digit = {
    val sum = l.zipWithIndex.map { case (digit, index) =>
      val weight = if ((index + 1) % 2 == 0) 3 else 1
      digit * weight
    }.sum
    (10 - sum % 10) % 10
  }

  // TODO 4.8
  def verifyCode(code: List[(Parity, Digit)]): Option[String] = {
    if (code.length != 13) None
    else if (checkDigit(code.map(_._2)) == code.last._2) None
    else {
      firstDigit(code.tail) match {
        case None => None
        case Some(first) =>
          if (first != code.head._2) None
          else Some(code.map(_._2).mkString)
      }
    }
  }

  // TODO 4.9
  def solve(rle: List[(Int, Bit)]): Option[String] = {
    val tail = findLast12Digits(rle)
    firstDigit(tail) match {
      case None => None
      case Some(head) => verifyCode((NoParity, head) :: tail)
    }
  }

  def checkRow(row: List[Pixel]): List[List[(Int, Bit)]] = {
    val rle = runLength(row);

    def condition(sl: List[(Int, Pixel)]): Boolean = {
      if (sl.isEmpty) false
      else if (sl.size < 59) false
      else sl.head._2 == 1 &&
        sl.head._1 == sl.drop(2).head._1 &&
        sl.drop(56).head._1 == sl.drop(58).head._1
    }

    rle.sliding(59, 1)
      .filter(condition)
      .toList
      .map(_.map(pair => (pair._1, toBit(pair._2))))
  }
}
