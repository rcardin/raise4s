package in.rcard.raise4s

import in.rcard.raise4s.Raise.*
import in.rcard.raise4s.Raise.given
import org.scalatest.EitherValues.*
import org.scalatest.TryValues.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.flatspec.AsyncFlatSpec
import org.scalatest.matchers.should.Matchers

import java.io.IOException
import scala.util.Failure
import scala.util.Success
import scala.util.Try
import scala.util.control.NonFatal

class RaiseSpec extends AsyncFlatSpec with Matchers {

  "Raise effect" should "be able to raise a typed error" in {
    val actualResult = Raise.run {
      Raise {
        Raise.raise("Error")
      }
    }

    actualResult shouldBe "Error"
  }

  it should "be able to run a block that does not raise an error" in {
    val actualResult = Raise.run {
      Raise {
        42
      }
    }

    actualResult shouldBe 42
  }

  it should "not catch exceptions" in {
    assertThrows[RuntimeException] {
      Raise.run {
        Raise { throw new RuntimeException("Boom!") }
      }
    }
  }

  it should "nest successfully with differently-typed instances" in {
    val actual = Raise.either {
      Raise.option {
        Raise.raise("error")
      }
    }

    actual should be(Left("error"))
  }

  "withDefault" should "be able to provide a default value if an error is risen" in {
    val actualResult = Raise.withDefault(42) {
      Raise.raise("Error")
      43
    }

    actualResult shouldBe 42
  }

  it should "not provide any default value if no error is risen" in {
    val actualResult = Raise.withDefault(42) {
      24
    }

    actualResult shouldBe 24
  }

  "recover" should "be able to recover from an error" in {
    val actualResult = Raise.recover {
      Raise.raise("Error")
      43
    } { case "Error" => 42 }

    actualResult shouldBe 42
  }

  it should "not recover from an error if the error is not the expected one" in {
    assertThrows[RuntimeException] {
      Raise.recover {
        Raise.raise("Error")
      } { case "Boom!" => 42 }
    }
  }

  it should "do not recover if no error is risen" in {
    val actualResult = Raise.recover {
      42
    } { case "Error" => 24 }

    actualResult shouldBe 42
  }

  "Raise.either" should "be able to return an Either with the error as the Left value" in {
    val actualResult: Either[String, Int] = Raise.either {
      Raise.raise("Error")
      42
    }

    actualResult shouldBe Left("Error")
  }

  it should "be able to return an Either with the result as the Right value" in {
    val actualResult: Either[String, Int] = Raise.either {
      42
    }

    actualResult shouldBe Right(42)
  }

  "Raise.option" should "be able to return an Option with the result as a Some" in {
    val actualResult: Option[Int] = Raise.option {
      42
    }

    actualResult shouldBe Some(42)
  }

  it should "be able to return an Option with None if an error is risen" in {
    val actualResult: Option[Int] = Raise.option {
      Raise.raise(None)
      42
    }

    actualResult shouldBe None
  }

  "Raise.nullable" should "be able to return a nullable value with the result" in {
    val actualResult: Int | Null = Raise.nullable {
      42
    }

    actualResult shouldBe 42
  }

  it should "be able to return a nullable value with null if an error is risen" in {
    val actualResult: Int | Null = Raise.nullable {
      Raise.raise(null)
      42
    }

    actualResult shouldBe null.asInstanceOf[Int | Null]
  }

  "Raise.ignore" should "ignore errors when using ignore with Unit-returning blocks" in {
    var sideEffect = 0

    Raise.ignore {
      sideEffect = 1
      Raise.raise("Error")
      sideEffect = 2
    }

    sideEffect shouldBe 1
  }

  it should "execute successfully when using ignore with no errors" in {
    var sideEffect = 0

    Raise.ignore {
      sideEffect = 42
    }

    sideEffect shouldBe 42
  }

  "Raise.onError" should "invoke callback when error is raised" in {
    var capturedError: Option[String] = None

    Raise.onError {
      Raise.raise("TestError")
    } { error =>
      capturedError = Some(error)
    }

    capturedError shouldBe Some("TestError")
  }

  it should "receive the correct error value in callback" in {
    var capturedError: Option[Int] = None

    Raise.onError {
      Raise.raise(42)
    } { error =>
      capturedError = Some(error)
    }

    capturedError shouldBe Some(42)
  }

  it should "NOT invoke callback on success" in {
    var callbackInvoked = false

    Raise.onError {
      val x = 1 + 1
    } { _ =>
      callbackInvoked = true
    }

    callbackInvoked shouldBe false
  }

  it should "preserve side effects in block before error" in {
    var blockSideEffect               = 0
    var capturedError: Option[String] = None

    Raise.onError {
      blockSideEffect = 1
      Raise.raise("Error")
      blockSideEffect = 2
    } { error =>
      capturedError = Some(error)
    }

    blockSideEffect shouldBe 1
    capturedError shouldBe Some("Error")
  }

  it should "allow exceptions from callback to propagate" in {
    assertThrows[RuntimeException] {
      Raise.onError {
        Raise.raise("Error")
      } { _ =>
        throw new RuntimeException("Callback failed")
      }
    }
  }

  it should "work with custom error types" in {
    case class CustomError(code: Int, message: String)
    var capturedError: Option[CustomError] = None

    Raise.onError {
      Raise.raise(CustomError(404, "Not Found"))
    } { error =>
      capturedError = Some(error)
    }

    capturedError shouldBe Some(CustomError(404, "Not Found"))
  }

  it should "allow side effects in callback" in {
    var loggedError = ""

    Raise.onError {
      Raise.raise("Critical")
    } { error =>
      loggedError = s"Logged: $error"
    }

    loggedError shouldBe "Logged: Critical"
  }

  "ensure" should "raise an error if a condition is not met" in {
    val meaningOfLife = 42
    val actualResult = Raise.run {
      Raise.ensure(meaningOfLife == 43)("Error")
    }

    actualResult shouldBe "Error"
  }

  it should "not raise an error if a condition is met" in {
    val meaningOfLife = 42
    val actualResult = Raise.run {
      Raise.ensure(meaningOfLife == 42)("Error")
      42
    }

    actualResult shouldBe 42
  }

  "ensureNotNull" should "return the value if it is not null" in {
    val actualResult = Raise.run {
      Raise.ensureNotNull(42) { "error" }
    }
    actualResult should be(42)
  }

  it should "return the error if the value is null" in {
    val actualResult = Raise.run {
      Raise.ensureNotNull(null) { 43 }
    }
    actualResult should be(43)
  }

  "Raise.catching" should "be able to catch an exception and raise a typed error" in {
    val actualResult = Raise.run {
      Raise.catching {
        throw new RuntimeException("Boom!")
      } { case ex => ex.getMessage }
    }

    actualResult shouldBe "Boom!"
  }

  it should "not catch a fatal exception" in {
    assertThrows[OutOfMemoryError] {
      Raise.run {
        Raise.catching {
          throw new OutOfMemoryError("Boom!")
        } { case ex => ex.getMessage }
      }
    }
  }

  it should "not raise any error if no exception is thrown" in {
    val actualResult = Raise.run {
      Raise.catching {
        42
      } { case ex => ex.getMessage }
    }

    actualResult shouldBe 42
  }

  it should "be able to catch an exception of a given type and raise it" in {
    val actualResult = Raise.run {
      Raise.catching[IOException, Int] {
        throw new IOException("Boom!")
      }
    }

    actualResult shouldBe a[IOException]
    actualResult.asInstanceOf[IOException].getMessage shouldBe "Boom!"
  }

  it should "not catch an exception of a different type" in {
    assertThrows[RuntimeException] {
      Raise.run {
        Raise.catching[IOException, Int] {
          throw new RuntimeException("Boom!")
        }
      }
    }
  }

  it should "not raise an fatal exception" in {
    assertThrows[OutOfMemoryError] {
      Raise.run {
        Raise.catching[OutOfMemoryError, Int] {
          throw new OutOfMemoryError("Boom!")
        }
      }
    }
  }

  it should "catch subclasses of E" in {
    val result = Raise.either[RuntimeException, Int] {
      Raise.catching[RuntimeException, Int](throw new ArithmeticException("/ by zero"))
    }
    result match
      case Left(ex) => ex shouldBe a[ArithmeticException]
      case Right(_) => fail("expected Left")
  }

  it should "not catch sibling exceptions unrelated to E" in {
    assertThrows[ArithmeticException] {
      Raise.either[IllegalArgumentException, Int] {
        Raise.catching[IllegalArgumentException, Int](throw new ArithmeticException("/ by zero"))
      }
    }
  }

  it should "let a raised logical error pass without a call to mapException" in {
    var mapperCalled = false

    val result = Raise.either[String, Int] {
      Raise.catching[String, Int] {
        Raise.raise("original")
      } { _ =>
        mapperCalled = true
        "mapped"
      }
    }

    result shouldBe Left("original")
    mapperCalled shouldBe false
  }

  it should "not catch a raised logical error that is a subtype of E" in {
    val original = new Exception("original")

    val result = Raise.either[Throwable, Int] {
      Raise.catching[Throwable, Int] {
        Raise.raise(original)
      }
    }

    result shouldBe Left(original)
  }

  it should "let a traced logical error pass without a call to mapException" in {
    given TraceWith[String] = _ => ()

    val result = Raise.either[String, Int] {
      Raise.traced[String, Int] {
        Raise.catching[String, Int] {
          Raise.raise("original")
        } { _ => "mapped" }
      }
    }

    result shouldBe Left("original")
  }

  it should "not catch a traced logical error that is a subtype of E" in {
    given TraceWith[Throwable] = _ => ()
    val original               = new Exception("original")

    val result = Raise.either[Throwable, Int] {
      Raise.traced[Throwable, Int] {
        Raise.catching[Throwable, Int] {
          Raise.raise(original)
        }
      }
    }

    result shouldBe Left(original)
  }

  it should "map the exception of a tracing strategy that throws the trace" in {
    given TraceWith[String] = trace => throw trace

    val result = Raise.either[String, Int] {
      Raise.catching[String, Int] {
        Raise.traced[String, Int] {
          Raise.raise("original")
        }
      } { _ => "mapped" }
    }

    result shouldBe Left("mapped")
  }

  it should "catch the exception of a tracing strategy that throws the trace" in {
    given TraceWith[Throwable] = trace => throw trace
    val original               = new Exception("original")

    val result = Raise.either[Throwable, Int] {
      Raise.catching[Throwable, Int] {
        Raise.traced[Throwable, Int] {
          Raise.raise(original)
        }
      }
    }

    result.left.value shouldBe a[Raise.Traced[?]]
  }

  "withError" should "return the value if it is not an error" in {
    val actual = Raise.either {
      Raise.withError[Int, String, Int](s => s.length) { 42 }
    }

    actual should be(Right(42))
  }

  it should "return the transformed error if the value is an error" in {
    val actual = Raise.either {
      Raise.withError[Int, String, Int](s => s.length) { Raise.raise("error") }
    }

    actual should be(Left(5))
  }

  "MapError" should "allow defining a strategy that maps an error to another one" in {
    val finalLambda: Raise[Int] ?=> String = {
      given MapError[String, Int] = MapError { _.length }
      Raise.raise("Oops!")
    }
    val result: Int | String = Raise.run(finalLambda)
    result shouldBe 5
  }

  it should "return the happy path value if no error is raised" in {
    val finalLambda: Raise[Int] ?=> String = {
      given MapError[String, Int] = MapError { _.length }
      "Hello"
    }
    val result: Int | String = Raise.run(finalLambda)
    result shouldBe "Hello"
  }

  "Either.value" should "return the value for a Right instance" in {
    val one: Either[Nothing, Int] = Right(1)

    val actualResult = Raise.run {
      one.value
    }

    actualResult should be(1)
  }

  it should "raise an error for a Left instance" in {
    val left: Either[String, Int] = Left("Error")

    val actualResult = Raise.run {
      left.value
    }

    actualResult should be("Error")
  }

  "Option.value" should "return the value for a Some instance" in {
    val some: Option[Int] = Some(1)

    val actualResult = Raise.run {
      some.value
    }

    actualResult should be(1)
  }

  it should "raise an error for a None instance" in {
    val none: Option[Int] = None

    val actualResult = Raise.run {
      none.value
    }

    actualResult should be(None)
  }

  "Try.value" should "return the value for a Success instance" in {
    val one: Try[Int] = Success(1)

    val actualResult = Raise.run {
      one.value
    }

    actualResult should be(1)
  }

  it should "raise an error for a Failure instance" in {
    val exception         = new RuntimeException("Error")
    val failure: Try[Int] = Failure(exception)

    val actualResult = Raise.run {
      failure.value
    }

    actualResult should be(exception)
  }

  "mapAccumulating" should "map all the element of the iterable" in {

    val actualResult = Raise.run {
      Raise.mapAccumulating(List(1, 2, 3, 4, 5)) { _ + 1 }
    }

    actualResult shouldBe List(2, 3, 4, 5, 6)
  }

  it should "accumulate all the errors" in {
    val actual = Raise.run {
      Raise.mapAccumulating(List(1, 2, 3, 4, 5)) { value =>
        if (value % 2 == 0) {
          Raise.raise(value.toString)
        } else {
          value
        }
      }
    }

    actual shouldBe List("2", "4")
  }

  case class TestError(errors: List[String])
  def combineErrors(error1: TestError, error2: TestError): TestError =
    TestError(error1.errors ++ error2.errors)

  "mapAccumulating with combine function" should "map all the element of the iterable" in {

    val actualResult = Raise.run {
      Raise.mapAccumulating(List(1, 2, 3, 4, 5), combineErrors) { value1 =>
        value1 + 1
      }
    }

    actualResult shouldBe List(2, 3, 4, 5, 6)
  }

  it should "accumulate all the errors using the combine function" in {

    val actualResult = Raise.run {
      Raise.mapAccumulating(List(1, 2, 3, 4, 5), combineErrors) { value =>
        if (value % 2 == 0) {
          Raise.raise(TestError(List(value.toString)))
        } else {
          value
        }
      }
    }

    actualResult shouldBe TestError(List("2", "4"))
  }

  "accumulate" should "combine different values" in {

    val actualResult = Raise.run {
      Raise.accumulate[List, String, List[Int]] {
        val a = accumulating { 1 }
        val b = accumulating { 2 }
        val c = accumulating { 3 }

        List(a, b, c)
      }
    }

    actualResult should be(List(1, 2, 3))
  }

  it should "accumulate errors" in {

    case class Person(name: String, age: Int)

    def validatePerson(name: String, age: Int): Raise[String] ?=> Person = {
      if (name.isEmpty) Raise.raise("Empty name")
      else if (age < 0) Raise.raise("Negative age")
      else Person(name, age)
    }

    val actualResult = Raise.run {
      Raise.accumulate[List, String, String] {
        val p1 = accumulating { validatePerson("Alice", 30) }
        val p2 = accumulating { validatePerson("", 25) }
        val p3 = accumulating {
          validatePerson("Charlie", -5)
        }

        s"People: ${p1.name}, ${p2.name}, ${p3.name}"
      }
    }

    actualResult should be(List("Empty name", "Negative age"))
  }

  it should "map all the element of the list" in {
    val actualResult = Raise.run {
      accumulate[List, String, List[Int]] {
        List(1, 2, 3, 4, 5).map { i =>
          accumulating { i + 1 }
        }
      }
    }

    actualResult shouldBe List(2, 3, 4, 5, 6)
  }

  it should "accumulate all the errors" in {
    val actualResult = Raise.run[List[String], List[Int]] {
      accumulate[List, String, List[Int]] {
        val result = List(1, 2, 3, 4, 5).map { i =>
          accumulating {
            if (i % 2 == 0) {
              Raise.raise(i.toString)
            } else {
              i
            }
          }
        }
        result
      }
    }

    actualResult shouldBe List("2", "4")
  }

  "TraceWith" should "allow defining a strategy that trace the error and then raise it" in {
    val queue = collection.mutable.ListBuffer.empty[String]
    given TraceWith[String] = trace => {
      queue += trace.original
      trace.printStackTrace()
    }

    val lambda: Raise[String] ?=> Int = traced {
      raise("Oops!")
    }

    val actual: String | Int = Raise.run(lambda)

    actual shouldBe "Oops!"
    queue should contain("Oops!")
  }

  it should "return the happy path value if no error is raised" in {
    val queue = collection.mutable.ListBuffer.empty[String]
    given TraceWith[String] = trace => {
      queue += trace.original
      trace.printStackTrace()
    }

    val lambda: Raise[String] ?=> Int = traced {
      42
    }

    val actual: Int | String = Raise.run(lambda)

    actual shouldBe 42
    queue shouldBe empty
  }

  it should "use the default tracing strategy" in {
    import in.rcard.raise4s.Raise.given

    val lambda: Raise[String] ?=> Int = traced {
      raise("Oops!")
    }

    val actual: String | Int = Raise.run(lambda)

    actual shouldBe "Oops!"
  }

  it should "leave the error of an outer tracer to that tracer in a nested block" in {
    val outerSeen           = collection.mutable.ListBuffer.empty[String]
    val innerSeen           = collection.mutable.ListBuffer.empty[Int]
    given TraceWith[String] = trace => outerSeen += trace.original
    given TraceWith[Int]    = trace => innerSeen += trace.original

    val result = Raise.either[String, Int] {
      traced[String, Int] {
        val outer = summon[Raise[String]]
        Raise.recover[Int, Int] {
          traced[Int, Int] {
            outer.raise("boom")
          }
        } { i => i }
      }
    }

    result shouldBe Left("boom")
    outerSeen.toList shouldBe List("boom")
    innerSeen shouldBe empty
  }

  it should "not let an inner tracer of the same error type take the outer error" in {
    given TraceWith[String] = _ => ()

    val result = Raise.either[String, Int] {
      traced[String, Int] {
        val outer = summon[Raise[String]]
        Raise.recover[String, Int] {
          traced[String, Int] {
            outer.raise("boom")
          }
        } { _ => 42 }
      }
    }

    result shouldBe Left("boom")
  }

  it should "not let a Try in the block take a raised error" in {
    val seen                = collection.mutable.ListBuffer.empty[String]
    given TraceWith[String] = trace => seen += trace.original

    val result = Raise.either[String, Int] {
      traced[String, Int] {
        Try { Raise.raise("boom"): Int }.getOrElse(0)
      }
    }

    result shouldBe Left("boom")
    seen.toList shouldBe List("boom")
  }

  it should "not let a NonFatal handler in the block take a raised error" in {
    val seen                = collection.mutable.ListBuffer.empty[String]
    given TraceWith[String] = trace => seen += trace.original

    val result = Raise.either[String, Int] {
      traced[String, Int] {
        try Raise.raise("boom")
        catch { case NonFatal(_) => 0 }
      }
    }

    result shouldBe Left("boom")
    seen.toList shouldBe List("boom")
  }

  it should "not let a RuntimeException handler in the block take a raised error" in {
    given TraceWith[String] = _ => ()

    val result = Raise.either[String, Int] {
      traced[String, Int] {
        try Raise.raise("boom")
        catch { case _: RuntimeException => 0 }
      }
    }

    result shouldBe Left("boom")
  }

  it should "not let an Exception handler in the block take a raised error" in {
    given TraceWith[String] = _ => ()

    val result = Raise.either[String, Int] {
      traced[String, Int] {
        try Raise.raise("boom")
        catch { case _: Exception => 0 }
      }
    }

    result shouldBe Left("boom")
  }

  it should "give the strategy a stack trace that shows where the code raised the error" in {
    def raiseBoom(using Raise[String]): Int = Raise.raise("boom")
    var methods                             = List.empty[String]
    given TraceWith[String] = trace => methods = trace.getStackTrace.map(_.getMethodName).toList

    Raise.either[String, Int] {
      traced[String, Int] {
        Try(raiseBoom).getOrElse(0)
      }
    }

    atLeast(1, methods) should startWith("raiseBoom")
  }

  it should "leave the error of an outer tracer to that tracer through a Try in a nested block" in {
    val outerSeen           = collection.mutable.ListBuffer.empty[String]
    val innerSeen           = collection.mutable.ListBuffer.empty[Int]
    given TraceWith[String] = trace => outerSeen += trace.original
    given TraceWith[Int]    = trace => innerSeen += trace.original

    val result = Raise.either[String, Int] {
      traced[String, Int] {
        val outer = summon[Raise[String]]
        Raise.recover[Int, Int] {
          traced[Int, Int] {
            Try { outer.raise("boom"): Int }.getOrElse(0)
          }
        } { i => i }
      }
    }

    result shouldBe Left("boom")
    outerSeen.toList shouldBe List("boom")
    innerSeen shouldBe empty
  }

  it should "not let an inner tracer of the same error type take the outer error through a Try" in {
    val outerSeen = collection.mutable.ListBuffer.empty[String]
    val innerSeen = collection.mutable.ListBuffer.empty[String]

    val result = Raise.either[String, Int] {
      traced[String, Int] {
        val outer = summon[Raise[String]]
        Raise.recover[String, Int] {
          traced[String, Int] {
            Try { outer.raise("boom"): Int }.getOrElse(0)
          }(using trace => innerSeen += trace.original)
        } { _ => 42 }
      }(using trace => outerSeen += trace.original)
    }

    result shouldBe Left("boom")
    outerSeen.toList shouldBe List("boom")
    innerSeen shouldBe empty
  }

  "infix type" should "allow tracking errors in a more concise way" in {

    val lambda: Int raises String = {
      Raise.raise("Oops!")
    }

    val actual: String | Int = Raise.run(lambda)

    actual shouldBe "Oops!"
  }

  "rethrowError" should "handle a program that does not raise an error" in {
    def program(using Raise[Throwable]): Int = {
      val x = 21
      val y = 21
      x + y
    }

    val result = program(using Raise.rethrowError)

    result shouldBe 42
  }

  it should "handle a program that raises an error by rethrowing it" in {
    def program(using Raise[Throwable]): Int = {
      Raise.raise(new RuntimeException("Something went wrong"))
      42
    }

    assertThrows[RuntimeException] {
      program(using Raise.rethrowError)
    }
  }

  it should "handle a program that raises an IOException by rethrowing it" in {
    def program(using Raise[Throwable]): String = {
      val data = "start"
      Raise.raise(new IOException("File not found"))
      data + " end"
    }

    val exception = intercept[IOException] {
      program(using Raise.rethrowError)
    }

    exception.getMessage shouldBe "File not found"
  }

  "Polymorphic accumulate" should "work with List collector when no errors occur" in {
    val result: Either[List[String], Int] = Raise.either {
      Raise.accumulate[List, String, Int] {
        1
      }
    }

    result should be(Right(1))
  }

  it should "raise List with one error" in {
    val result: Either[List[String], Int] = Raise.either {
      Raise.accumulate[List, String, Int] {
        val a = accumulating { Raise.raise("error1") }
        a
      }
    }

    result should be(Left(List("error1")))
  }

  it should "accumulate multiple errors in List" in {
    val result: Either[List[String], List[Int]] = Raise.either {
      Raise.accumulate[List, String, List[Int]] {
        val a = accumulating { Raise.raise("error1") }
        val b = accumulating { Raise.raise("error2") }
        List(a, b)
      }
    }

    result.left.map(_.toSet) should be(Left(Set("error1", "error2")))
  }

  it should "work with list transformations" in {
    val items = List(1, 2, 3, 4, 5)
    val result: Either[List[String], List[Int]] = Raise.either {
      Raise.accumulate[List, String, List[Int]] {
        val results = items.map { i =>
          accumulating {
            if (i % 2 == 0) Raise.raise(s"error$i")
            else i
          }
        }
        results
      }
    }

    result.left.map(_.toSet) should be(Left(Set("error2", "error4")))
  }

  it should "raise the error of a failed validation whose value is discarded" in {
    val result: Either[List[String], Int] = Raise.either {
      Raise.accumulate[List, String, Int] {
        accumulating[String, Unit] { Raise.raise("missing") }
        42
      }
    }

    result should be(Left(List("missing")))
  }

  it should "raise the errors when the block uses only a successful value" in {
    val result: Either[List[String], Int] = Raise.either {
      Raise.accumulate[List, String, Int] {
        val a = accumulating { 1 }
        accumulating[String, Unit] { Raise.raise("bad") }
        a
      }
    }

    result should be(Left(List("bad")))
  }

  it should "report the outer errors when an inner block reads a failed value of an outer scope" in {
    val result: Either[List[String], Int] = Raise.either {
      Raise.accumulate[List, String, Int] {
        val outer = accumulating[String, Int] { Raise.raise("outer") }
        Raise.accumulate[List, String, Int] {
          val value: Int = outer
          value + 1
        }
      }
    }

    result should be(Left(List("outer")))
  }

  it should "report the outer errors when an inner block reads a failed list of an outer scope" in {
    val result: Either[List[String], List[Int]] = Raise.either {
      Raise.accumulate[List, String, List[Int]] {
        val outer = List(1, 2).map { i =>
          accumulating[String, Int] { Raise.raise(i.toString) }
        }
        Raise.accumulate[List, String, List[Int]] {
          val values: List[Int] = outer
          values
        }
      }
    }

    result should be(Left(List("1", "2")))
  }

  "Raise.fold" should "run onError after the cleanup of the failed block" in {
    var closed = false

    val closedDuringRecovery = Raise.fold[String, Int, Boolean] {
      try Raise.raise("failure")
      finally closed = true
    }(_ => closed)(_ => false)

    closedDuringRecovery shouldBe true
  }

  it should "not let a catch in the block take an exception thrown by onError" in {
    assertThrows[IllegalStateException] {
      Raise.fold[String, Int, Int] {
        try Raise.raise("failure")
        catch { case _: IllegalStateException => 7 }
      }(_ => throw new IllegalStateException("callback"))(identity)
    }
  }

  it should "not let a Try in the block take a raised error" in {
    val result = Raise.fold[String, Int, String] {
      Try { Raise.raise("boom"): Int }.getOrElse(0)
    }(error => s"error: $error")(value => s"value: $value")

    result shouldBe "error: boom"
  }

  it should "not let a NonFatal handler in the block take a raised error" in {
    val result = Raise.fold[String, Int, String] {
      try Raise.raise("boom")
      catch { case NonFatal(_) => 0 }
    }(error => s"error: $error")(value => s"value: $value")

    result shouldBe "error: boom"
  }

  it should "not let a RuntimeException handler in the block take a raised error" in {
    val result = Raise.fold[String, Int, String] {
      try Raise.raise("boom")
      catch { case _: RuntimeException => 0 }
    }(error => s"error: $error")(value => s"value: $value")

    result shouldBe "error: boom"
  }

  it should "leave the error of an outer scope to that scope in a nested block" in {
    var innerHandlerCalls = 0

    val result = Raise.fold[String, Int, String] {
      val outer = summon[Raise[String]]
      Raise.fold[String, Int, Int] {
        outer.raise("outer")
      } { _ =>
        innerHandlerCalls += 1
        0
      }(identity)
    }(error => s"error: $error")(value => s"value: $value")

    result shouldBe "error: outer"
    innerHandlerCalls shouldBe 0
  }

  "Raise.either" should "not let a Try in the block take a raised error" in {
    val result: Either[String, Int] = Raise.either {
      Try { Raise.raise("boom"): Int }.getOrElse(0)
    }

    result shouldBe Left("boom")
  }

  it should "not let a NonFatal handler in the block take a raised error" in {
    val result: Either[String, Int] = Raise.either {
      try Raise.raise("boom")
      catch { case NonFatal(_) => 0 }
    }

    result shouldBe Left("boom")
  }

  it should "leave the error of an outer scope to that scope in a nested block" in {
    val result: Either[String, Either[String, Int]] = Raise.either {
      val outer = summon[Raise[String]]
      Raise.either[String, Int] {
        outer.raise("outer")
      }
    }

    result shouldBe Left("outer")
  }

  it should "leave the error of an outer scope to that scope through a Try in a nested block" in {
    val result: Either[String, Either[Int, Int]] = Raise.either {
      Raise.either[Int, Int] {
        Try { Raise.raise("outer"): Int }.getOrElse(0)
      }
    }

    result shouldBe Left("outer")
  }

  "Raise.recover" should "not let a Try in the block take a raised error" in {
    val result = Raise.recover[String, Int] {
      Try { Raise.raise("boom"): Int }.getOrElse(0)
    }(_ => -1)

    result shouldBe -1
  }

  "Raise.tapError" should "invoke callback when error is raised" in {
    var capturedError: Option[String] = None

    val result: String | Int = Raise.run {
      Raise.tapError[String, Int] {
        Raise.raise("TestError")
      } { error =>
        capturedError = Some(error)
      }
    }

    capturedError shouldBe Some("TestError")
    result shouldBe "TestError"
  }

  it should "re-raise the error to the outer Raise context after callback" in {
    val result: Either[String, Int] = Raise.either {
      Raise.tapError[String, Int] {
        Raise.raise("SomeError")
      } { _ => () }
    }

    result shouldBe Left("SomeError")
  }

  it should "NOT invoke callback on success and return result unchanged" in {
    var callbackInvoked = false

    val result: Either[String, Int] = Raise.either {
      Raise.tapError[String, Int] {
        42
      } { _ =>
        callbackInvoked = true
      }
    }

    callbackInvoked shouldBe false
    result shouldBe Right(42)
  }

  it should "propagate exceptions thrown inside the callback" in {
    assertThrows[RuntimeException] {
      Raise.either[String, Int] {
        Raise.tapError[String, Int] {
          Raise.raise("Error")
        } { _ =>
          throw new RuntimeException("Callback failed")
        }
      }
    }
  }

  it should "work with custom error types" in {
    case class CustomError(code: Int, message: String)
    var capturedError: Option[CustomError] = None

    val result: Either[CustomError, Int] = Raise.either {
      Raise.tapError[CustomError, Int] {
        Raise.raise(CustomError(404, "Not Found"))
      } { error =>
        capturedError = Some(error)
      }
    }

    capturedError shouldBe Some(CustomError(404, "Not Found"))
    result shouldBe Left(CustomError(404, "Not Found"))
  }

  private def int(value: Int): Raise[String] ?=> Int = {
    if value >= 2 then Raise.raise(value.toString)
    else value
  }
}
