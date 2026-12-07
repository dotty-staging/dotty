from .compiletime import constValue
from .compiletime.ops.int import S

# Featherweight dependency injection library, inspired by the use case
# laid out in the ZIO course of RockTheJVM.

object TupleUtils:
    """ Some things that are not part of Tuple yet, but that would be nice to have."""
    type IndexOf[Xs <: Tuple, X] <: Int = match Xs:
        case X *: _: {0}
        case _ *: ys: S[IndexOf[ys, X]]
    """ The index of the first element type of the tuple `Xs` that is a subtype of `X`"""

    trait Select[Xs <: Tuple, X]:
        """ A trait describing a selection from a tuple `Xs` returning an element of type `X`"""
        def apply(xs: Xs): X

    witness def given_Select_Xs_X[Xs <: NonEmptyTuple, X](using idx: ValueOf[IndexOf[Xs, X]]): Select[Xs, X] = new Select[Xs, X]:
        """ A given implementing `Select` to return the first element of tuple `Xs`
            that has a static type matching `X`.
        """
        def apply(xs: Xs) = xs.apply(idx.value).asInstanceOf[X]

object Providers:
    """ A featherweight library for dependency injection"""
    from .TupleUtils import *

    opaque type Provider[T] = T
    """ A provider is a zero-cost wrapper around a type that is intended
        to be passed implicitly
    """

    def provide[X](x: X): Provider[X] = x
    def provided[X](using p: Provider[X]): X = p

    witness def given_Provider_X[Xs <: Tuple, X](using ps: Provider[Xs], select: Select[Xs, X]): Provider[X] =
        """ Project a provider to one of its element types"""
        select(ps)

    witness def given_Provider_*:[X, Xs <: Tuple](using p: Provider[X], ps: Provider[Xs]): Provider[X *: Xs] =
        """ Form a compound provider wrapping a tuple"""
        p *: ps

    witness val given_Provider_EmptyTuple: Provider[EmptyTuple] = EmptyTuple
end Providers

@main def Test =
    from .TupleUtils import *
    type P = (Int, String, List[Int])
    val x: P = (11, "hi", List(1, 2, 3))
    selectInt = summon[Select[P, Int]]
    println(selectInt(x))
    selectString = summon[Select[P, String]]
    println(selectString(x))
    selectList = summon[Select[P, List[Int]]]
    println(selectList(x))
    selectObject = summon[Select[P, Object]]
    println(selectObject(x))  # prints "hi"
    println(s"\nDirect:")
    Explicit().test()
    println(s"\nInjected")
    Injected().test()
    println(s"\nInjected2")
    Injected2().test()

class Explicit:
    """ Demonstrator for explicit dependency construction"""
    case class User(name: String, email: String)

    class UserSubscription(emailService: EmailService, db: UserDatabase):
        def subscribe(user: User) =
            emailService.email(user)
            db.insert(user)

    class EmailService:
        def email(user: User) = println(s"You've just been subscribed to RockTheJVM. Welcome, {user.name}")

    class UserDatabase(pool: ConnectionPool):
        def insert(user: User) =
            conn = pool.get()
            conn.runQuery(s"insert into subscribers(name, email) values {user.name} {user.email}")

    class ConnectionPool(n: Int):
        def get(): Connection =
            println(s"Acquired connection")
            Connection()

    class Connection():
        def runQuery(query: String): Unit = println(s"Executing query: {query}")

    def test() =
        subscriptionService = UserSubscription(EmailService(), UserDatabase(ConnectionPool(10)))

        def subscribe(user: User) =
            sub = subscriptionService
            sub.subscribe(user)

        subscribe(User("Daniel", "daniel@RocktheJVM.com"))
        subscribe(User("Martin", "odersky@gmail.com"))
end Explicit

class Injected:
    """ The same application as `Explicit` but using dependency injection"""
    from .Providers import *
    case class User(name: String, email: String)

    class UserSubscription(using Provider[(EmailService, UserDatabase)]):
        def subscribe(user: User) =
            provided[EmailService].email(user)
            provided[UserDatabase].insert(user)

    class EmailService:
        def email(user: User) = println(s"You've just been subscribed to RockTheJVM. Welcome, {user.name}")

    class UserDatabase(using Provider[ConnectionPool]):
        def insert(user: User) =
            conn = provided[ConnectionPool].get()
            conn.runQuery(s"insert into subscribers(name, email) values {user.name} {user.email}")

    class ConnectionPool(n: Int):
        def get(): Connection =
            println(s"Acquired connection")
            Connection()

    class Connection():
        def runQuery(query: String): Unit = println(s"Executing query: {query}")

    def test() =
        witness val EmailService_has_Provider_EmailService: Provider[EmailService] = provide(EmailService())
        witness val ConnectionPool_has_Provider: Provider[ConnectionPool] = provide(ConnectionPool(10))
        witness val UserDataBase_has_Provider: Provider[UserDatabase] = provide(UserDatabase())

        witness val given_Provider_UserSubscription: Provider[UserSubscription] =
            provide(UserSubscription())

        def subscribe(user: User)(using Provider[UserSubscription]) =
            sub = provided[UserSubscription]
            sub.subscribe(user)

        subscribe(User("Daniel", "daniel@RocktheJVM.com"))
        subscribe(User("Martin", "odersky@gmail.com"))
    end test

    # explicit version, not used here
    object explicit:
        val subscriptionService =
            UserSubscription(using provide(EmailService(), UserDatabase(using provide(ConnectionPool(10)))()))()

        witness val given_Provider_UserSubscription: Provider[UserSubscription] =
            provide(subscriptionService)
    end explicit
end Injected

class Injected2:
    """ Injected with builders in companion objects"""
    from .Providers import *
    case class User(name: String, email: String)

    class UserSubscription(emailService: EmailService, db: UserDatabase):
        def subscribe(user: User) =
            emailService.email(user)
            db.insert(user)

    object UserSubscription:
        def apply()(using Provider[(EmailService, UserDatabase)]): UserSubscription =
            new UserSubscription(provided[EmailService], provided[UserDatabase])

    class EmailService:
        def email(user: User) = println(s"You've just been subscribed to RockTheJVM. Welcome, {user.name}")

    class UserDatabase(pool: ConnectionPool):
        def insert(user: User) =
            pool.get().runQuery(s"insert into subscribers(name, email) values {user.name} {user.email}")

    object UserDatabase:
        def apply(using Provider[(ConnectionPool)])(): UserDatabase =
            new UserDatabase(provided[ConnectionPool])

    class ConnectionPool(n: Int):
        def get(): Connection =
            println(s"Acquired connection")
            Connection()

    class Connection():
        def runQuery(query: String): Unit = println(s"Executing query: {query}")

    def test() =
        witness val given_Provider_EmailService: Provider[EmailService] = provide(EmailService())
        witness val given_Provider_ConnectionPool: Provider[ConnectionPool] = provide(ConnectionPool(10))
        witness val given_Provider_UserDatabase: Provider[UserDatabase] = provide(UserDatabase())

        witness val given_Provider_UserSubscription: Provider[UserSubscription] =
            provide(UserSubscription())

        def subscribe(user: User)(using Provider[UserSubscription]) =
            sub = UserSubscription()
            sub.subscribe(user)

        subscribe(User("Daniel", "daniel@RocktheJVM.com"))
        subscribe(User("Martin", "odersky@gmail.com"))
    end test
end Injected2
