//TIP To <b>Run</b> code, press <shortcut actionId="Run"/> or click the <icon src="AllIcons.Actions.Execute"/> icon in the gutter.

/**
 *
 * https://claude.ai/chat/abf33cd7-9432-4b55-a59a-450e9a0236b2
 *
 * The Visitor pattern lets you add new operations to a class hierarchy without modifying the classes themselves.
 * Here's a clean Scala implementation:Here's a complete Scala implementation of the Visitor pattern using a simple
 * expression tree as the example domain.
 */

// -- Element Hierarchy -----------------------------------------------------------------------------------------------
trait Expr {
  def accept[A](v: Visitor[A]): A
}

case class Num(value: Double) extends Expr {
  override def accept[A](v: Visitor[A]): A = v.visitNum(this)
}

case class Add(left: Expr, right: Expr) extends Expr {
  override def accept[A](v: Visitor[A]): A = v.visitAdd(this)
}

case class Mul(left: Expr, right: Expr) extends Expr {
  override def accept[A](v: Visitor[A]): A = v.visitMul(this)
}

// -- Visitor Trait -----------------------------------------------------------------------------------------------
trait Visitor[A] {
  def visitNum(n: Num): A
  def visitAdd(a: Add): A
  def visitMul(a: Mul): A
}

// -- Concrete Visitors -----------------------------------------------------------------------------------------------
object EvalVisitor extends Visitor[Double] {
  override def visitNum(n: Num): Double = n.value
  override def visitAdd(a: Add): Double = a.left.accept(this) + a.right.accept(this)
  override def visitMul(a: Mul): Double = a.left.accept(this) * a.right.accept(this)
}

object PrintVisitor extends Visitor[String] {
  override def visitNum(n: Num): String = n.value.toString
  override def visitAdd(a: Add): String = s"(${a.left.accept(this)} + ${a.right.accept(this)})"
  override def visitMul(a: Mul): String = s"(${a.left.accept(this)} * ${a.right.accept(this)})"
}

// -- Concrete Visitors -----------------------------------------------------------------------------------------------
object Main {
  def main(args: Array[String]): Unit = {
    val expr = Add(Mul(Num(2), Num(3)), Num(4))   // (2 * 3) + 4

    println(expr.accept(PrintVisitor))    // -> ((2.0 * 3.0) + 4.0)
    println(expr.accept(EvalVisitor))     // -> 10.0
  }
}

