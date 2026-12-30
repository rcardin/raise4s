package in.rcard.raise4s

import in.rcard.raise4s.Raise.MapError
import in.rcard.raise4s.Raise.mapTo
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MapToSpec extends AnyFlatSpec with Matchers {

  private case class User(id: String)

  private def findUser(id: String): User raises String = Raise.raise(s"User $id not found")

  private def loadUser(id: String)(using String mapTo Int): User = findUser(id)

  private def knownUser(id: String)(using String mapTo Int): User = User(id)

  "mapTo" should "map the raised error with an anonymous given instance" in {
    val program: User raises Int = {
      given (String mapTo Int) = MapError { _.length }
      findUser("42")
    }

    val result: Int | User = Raise.run(program)

    result shouldBe 17
  }

  it should "map the raised error with a named given instance" in {
    val program: User raises Int = {
      given stringToLength: (String mapTo Int) = MapError { _.length }
      findUser("42")
    }

    val result: Int | User = Raise.run(program)

    result shouldBe 17
  }

  it should "map the raised error when it is the type of a context parameter" in {
    val program: User raises Int = {
      given (String mapTo Int) = MapError { _.length }
      loadUser("42")
    }

    val result: Int | User = Raise.run(program)

    result shouldBe 17
  }

  it should "return the value when the block raises no error" in {
    val program: User raises Int = {
      given (String mapTo Int) = MapError { _.length }
      knownUser("42")
    }

    val result: Int | User = Raise.run(program)

    result shouldBe User("42")
  }

  it should "be the same type as MapError" in {
    val program: User raises Int = {
      given MapError[String, Int] = MapError { _.length }
      loadUser("42")
    }

    val result: Int | User = Raise.run(program)

    result shouldBe 17
  }
}
