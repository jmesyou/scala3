//> using options -language:experimental.inlineTraits
inline trait A:
	sealed class InnerA:
		val x = new InnerB

	sealed class InnerB:
		val x = 10

class B extends A:
	val y = 10
