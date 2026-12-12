//> using options -language:experimental.inlineTraits
inline trait A[T]:
  object Inner: // error: inline traits may not define objects or enums
    val x: T = ???

class B extends A[Int]:
  def i: Int = Inner.x
