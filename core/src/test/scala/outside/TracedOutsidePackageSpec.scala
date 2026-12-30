package outside

import in.rcard.raise4s.Raise
import in.rcard.raise4s.Raise.TraceWith
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Try

class TracedOutsidePackageSpec extends AnyFlatSpec with Matchers {

  "Raise.traced" should "trace and raise the error in code outside the package of the library" in {
    val seen                = collection.mutable.ListBuffer.empty[String]
    given TraceWith[String] = trace => seen += trace.original

    val result = Raise.either[String, Int] {
      Raise.traced[String, Int] {
        Try { Raise.raise("boom"): Int }.getOrElse(0)
      }
    }

    result shouldBe Left("boom")
    seen.toList shouldBe List("boom")
  }
}
