//> using options -language:experimental.inlineTraits
inline trait A[T]:
  trait Tr:
    def get: T
  class Inner:
    def foo(t: T): T = t
    val v: Int = 1
    def self: Inner = this
    def sibling: Other = new Other
  class Other:
    val w = 2
    def mk: Inner = new Inner
  def make: Inner = new Inner
  def useMake: Int = make.v + make.self.v
  def tr(t: T): Tr = new Tr { def get = t }

class B extends A[Int]:
  class C extends Tr:
    def get = 1

def viaGeneric(a: A[Int]): Int = a.make.v + a.useMake

@main def Test =
  val b = B()
  println(b.make.foo(5))
  println(viaGeneric(b))
  println(b.tr(7).get)
  val i: b.Inner = b.make.self
  println(i.foo(2))
  println(i.sibling.mk.sibling.w)
  println(b.C().get)
  // The copy of Inner in B is what gets instantiated and what the generic methods return
  println(b.make.getClass.getName)
  println(classOf[b.Inner].getSuperclass.getName)
  // The method of the copy is specialized to Int
  println(classOf[b.Inner].getMethod("foo", classOf[Int]).getReturnType)
