package in.rcard.raise4s

import in.rcard.raise4s.Raise.AccumulateScope
import in.rcard.raise4s.Raise.AccumulationError
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AccumulateScopeSpec extends AnyFlatSpec with Matchers {

  "AccumulateScope" should "have no errors when no error was added" in {
    val scope = new AccumulateScope[String]

    scope.hasErrors shouldBe false
    scope.errors shouldBe List.empty
  }

  it should "have errors when an error was added" in {
    val scope = new AccumulateScope[String]

    scope.addError("Error")

    scope.hasErrors shouldBe true
    scope.errors shouldBe List("Error")
  }

  "accumulate" should "fail with an IllegalStateException if the accumulation stops with no errors" in {
    val actualException = intercept[IllegalStateException] {
      Raise.run {
        Raise.accumulate[List, String, Int] {
          throw AccumulationError(summon[AccumulateScope[String]])
        }
      }
    }

    actualException.getMessage shouldBe "AccumulationError thrown but no errors were accumulated"
  }
}
