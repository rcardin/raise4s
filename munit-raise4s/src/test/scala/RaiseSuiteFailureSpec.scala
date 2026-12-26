import in.rcard.raise4s.Raise
import in.rcard.raise4s.munit.RaiseSuite
import munit.FailException
import munit.FunSuite
import munit.TestOptions

import scala.concurrent.Await
import scala.concurrent.duration.DurationInt

class RaiseSuiteFailureSpec extends FunSuite {

  private class RaisingSuite extends RaiseSuite {
    testR[String]("named test") {
      Raise.raise("An error occurred")
    }

    testR[String](new TestOptions("test with options")) {
      Raise.raise("An error occurred")
    }
  }

  private val expectedMessage =
    "Expected the test not to raise any errors but it did with error 'An error occurred'"

  private def failureMessageOf(name: String): String = {
    val registeredTest = new RaisingSuite().munitTests().find(_.name == name).get
    val failure        = Await.result(registeredTest.body().failed, 5.seconds)
    failure.getCause match {
      case exception: FailException =>
        val marker    = s":${exception.location.line} "
        val firstLine = exception.getMessage.linesIterator.next()
        firstLine.substring(firstLine.indexOf(marker) + marker.length)
    }
  }

  test("testR with a name should fail with the raised error in the message") {
    assertEquals(failureMessageOf("named test"), expectedMessage)
  }

  test("testR with options should fail with the raised error in the message") {
    assertEquals(failureMessageOf("test with options"), expectedMessage)
  }
}
