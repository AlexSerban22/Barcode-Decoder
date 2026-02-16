import Types.{Bit, Digit, Even, NoParity, Odd, One, Parity, Pixel, Str, Zero}

import scala.annotation.tailrec
import scala.collection.immutable

object Decoder {
  // TODO 1.1
  def toBit(s: Char): Bit = {
    if (s == '0') Zero
    else One
  }
  def toBit(s: Int): Bit = {
    if (s == 0) Zero
    else One
  }

  // TODO 1.2
  def complement(c: Bit): Bit = {
    if (c == One) Zero
    else One
  }

  // TODO 1.3
  val LStrings: List[String] = List("0001101", "0011001", "0010011", "0111101", "0100011",
    "0110001", "0101111", "0111011", "0110111", "0001011")
  val leftOddList: List[List[Bit]] = {
    LStrings.map(_.toList.map(toBit))
  } // codificări L
  val rightList: List[List[Bit]] = {
    leftOddList.map(_.map(complement))
  } // codificări R
  val leftEvenList: List[List[Bit]] = {
    rightList.map(_.reverse)
  }// codificări  G
  
  // TODO 1.4
  def group[A](l: List[A]): List[List[A]] = {
    def aux(elem: A, acc: List[List[A]]): List[List[A]] = {
      acc match {
        case Nil => List(List(elem))
        case h :: t =>
          if (elem == h.head) (elem :: h) :: t
          else List(elem) :: acc
      }
    }

    l.foldRight(Nil)(aux)
  }
  
  // TODO 1.5
  def runLength[A](l: List[A]): List[(Int, A)] = {
    def aux(elems: List[A], acc: List[(Int, A)]): List[(Int, A)] = {
      (elems.length, elems.head) :: acc
    }

    group(l).foldRight(Nil)(aux)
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
      val new_b = this.b * other.b
      val new_a = this.a * other.b - other.a * this.b
      RatioInt(new_a, new_b)
    }
    def +(other: RatioInt): RatioInt = {
      val new_b = this.b * other.b
      val new_a = this.a * other.b + other.a * this.b
      RatioInt(new_a, new_b)
    }
    def *(other: RatioInt): RatioInt = {
      val new_b = this.b * other.b
      val new_a = this.a * other.a
      RatioInt(new_a, new_b)
    }
    def /(other: RatioInt): RatioInt = {
      val new_b = this.b * other.a
      val new_a = this.a * other.b
      RatioInt(new_a, new_b)
    }

    // TODO 2.2
    def compare(other: RatioInt): Int = {
      if (this.a * other.b < other.a * this.b) -1
      else if (this.a * other.b > other.a * this.b) 1
      else 0
    }
  }
  
  // TODO 3.1
  def scaleToOne[A](l: List[(Int, A)]): List[(RatioInt, A)] = {
    val total = l.foldRight(0)((pair, acc) => pair._1 + acc)
    l.map(pair => (RatioInt(pair._1, total), pair._2))
  }

  // TODO 3.2
  def scaledRunLength(l: List[(Int, Bit)]): (Bit, List[RatioInt]) = {
    (l.head._2, scaleToOne(l).map(_._1))
  }
  
  // TODO 3.3
  def toParities(s: Str): List[Parity] = {
    def toParity(c: Char): Parity = {
      if (c == 'G') Even
      else if (c == 'L') Odd
      else NoParity
    }
    s.map(toParity)
  }
  
  // TODO 3.4
  val PStrings: List[String] = List("LLLLLL", "LLGLGG", "LLGGLG", "LLGGGL", "LGLLGG",
    "LGGLLG", "LGGGLL", "LGLGLG", "LGLGGL", "LGGLGL")
  val leftParityList: List[List[Parity]] = {
    PStrings.map(string => toParities(string.toList))
  }

  // TODO 3.5
  type SRL = (Bit, List[RatioInt])
  val leftOddSRL:  List[SRL] = leftOddList.map(runLength).map(scaledRunLength)
  val leftEvenSRL:  List[SRL] = leftEvenList.map(runLength).map(scaledRunLength)
  val rightSRL:  List[SRL] = rightList.map(runLength).map(scaledRunLength)

  // TODO 4.1
  def distance(l1: SRL, l2: SRL): RatioInt = {
    if (l1._1 == l2._1) l1._2.zip(l2._2)
      .map(pair => (pair._1 - pair._2) * RatioInt(pair._1.compare(pair._2), 1))
      .foldRight(RatioInt(0,1))(_+_)
    else RatioInt(100,1)
  }
  
  // TODO 4.2
  def bestMatch(SRL_Codes: List[SRL], digitCode: SRL): (RatioInt, Digit) = {
    SRL_Codes.zipWithIndex
      .map(pair => (distance(pair._1, digitCode), pair._2))
      .min((pair1, pair2) => pair1._1.compare(pair2._1))
  }

  // TODO 4.3
  def bestLeft(digitCode: SRL): (Parity, Digit) = {
    val even = bestMatch(leftEvenSRL, digitCode)
    val odd = bestMatch(leftOddSRL, digitCode)
    if (even._1 < odd._1) (Even, even._2)
    else (Odd, odd._2)
  }
  
  // TODO 4.4
  def bestRight(digitCode: SRL): (Parity, Digit) = {
    (NoParity, bestMatch(rightSRL, digitCode)._2)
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
  def findLast12Digits(rle:  List[(Int, Bit)]): List[(Parity, Digit)] = {
    if (rle.length != 59) Nil
    else {
      val leftNumbers = chunksOf(4)(rle.slice(3, 27)).map(scaledRunLength).map(bestLeft)
      val rightNumbers = chunksOf(4)(rle.slice(32, 56)).map(scaledRunLength).map(bestRight)

      leftNumbers ++ rightNumbers
    }
  }

  // TODO 4.6
  def firstDigit(l: List[(Parity, Digit)]): Option[Digit] = {
    val idx = leftParityList.indexOf(l.take(6).map(_._1))
    if (idx >= 0) Some(idx)
    else None
  }

  // TODO 4.7
  def checkDigit(l: List[Digit]): Digit = {
    @tailrec
    def sum_loop(i: Int, acc: Digit): Digit = {
      if (i == l.length) acc
      else if (i % 2 == 0) sum_loop(i + 1, l(i) + acc)
      else sum_loop(i + 1, 3 * l(i) + acc)
    }

    (10 - sum_loop(0, 0) % 10) % 10
  }
  
  // TODO 4.8
  def verifyCode(code: List[(Parity, Digit)]): Option[String] = {
    if (code.length != 13) None
    else if (firstDigit(code.drop(1)).isEmpty || firstDigit(code.drop(1)).get != code.head._2) None
    else if (checkDigit(code.take(12).map(_._2)) != code.last._2) None
    else {
      Some(code.map(_._2).mkString)
    }
  }

  // TODO 4.9
  def solve(rle:  List[(Int, Bit)]): Option[String] = {
    val last = findLast12Digits(rle)
    val first = firstDigit(last)
    if (first.isEmpty) None
    else verifyCode((NoParity, first.get) :: last)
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


