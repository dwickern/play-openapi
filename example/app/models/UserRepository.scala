package models

import com.github.dwickern.jsonschema.Schema
import com.github.dwickern.jsonschema.Schema.ObjectSchema
import com.github.dwickern.jsonschema.Schema.annotations.example
import com.google.inject.ImplementedBy
import models.User
import play.api.libs.json.{Json, OFormat}

import javax.inject.Singleton
import scala.concurrent.Future

case class UserNotFound(
  @example("User not found")
  message: String,
)
object UserNotFound {
  def apply(id: Int): UserNotFound = UserNotFound(s"User $id not found")

  given OFormat[UserNotFound] = Json.format
  given ObjectSchema[UserNotFound] = Schema.derived
}

@ImplementedBy(classOf[MockUserRepository])
trait UserRepository {
  def create(user: User): Future[User]
  def fetchAll(): Future[List[User]]
  def fetchById(id: Int): Future[Either[UserNotFound, User]]
  def update(id: Int, user: User): Future[Either[UserNotFound, User]]
  def delete(id: Int): Future[Either[UserNotFound, Unit]]
}

@Singleton
class MockUserRepository extends UserRepository {
  private val users = scala.collection.mutable.Map(
    1 -> User(Some(1), "Alice"),
    2 -> User(Some(2), "Jeremy"),
    3 -> User(Some(3), "Bob", disabled = true),
  )

  def create(user: User): Future[User] = Future.successful {
    val nextId = users.keys.max + 1
    val created = user.copy(id = Some(nextId))
    users(nextId) = created
    created
  }

  def fetchAll() = Future.successful(users.values.toList)

  def fetchById(id: Int) = Future.successful(users.get(id).toRight(UserNotFound(id)))

  def update(id: Int, user: User) = Future.successful {
    users.get(id).toRight(UserNotFound(id)).map { _ =>
      val updated = user.copy(id = Some(id))
      users(id) = updated
      updated
    }
  }

  def delete(id: Int) = Future.successful {
    users.get(id).toRight(UserNotFound(id)).map { found =>
      users -= id
    }
  }
}
