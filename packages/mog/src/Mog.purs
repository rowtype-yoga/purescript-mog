-- | `Mog`: Om on Go. A computation that reads its capabilities from a context record, fails with
-- | named errors in a variant, and runs as Go's `IO`, so its parallel parts run on goroutines.
-- |
-- | ```purescript
-- | findUser :: forall r err. UserId -> Mog { users :: UserRepository | r } (userNotFound :: UserId | err) User
-- | findUser id = do
-- |   { users } <- ask
-- |   users.findById id # liftIO >>= note { userNotFound: id }
-- | ```
-- |
-- | A context with a `goContext :: Ref Context` field carries the Go context, and with it the
-- | current span: `withSpan` and `@~` set it for their block, and the logging, database and HTTP
-- | client helpers read it, so cancellation and tracing need no extra argument.
module Mog
  ( Mog(..)
  , ParMog(..)
  , runMog
  , liftIO
  , class LiftMog
  , mog
  , throw
  , throwWhen
  , throwUnless
  , throwLeftAs
  , note
  , handleErrors
  , handleErrors'
  , onError
  , mapError
  , class SingleError
  , GO_CONTEXT
  , module Reexports
  ) where

import Prelude

import Control.Monad.Error.Class (class MonadError, class MonadThrow, throwError)
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.Reader (class MonadAsk, class MonadReader, ReaderT, ask, asks, runReaderT)
import Control.Monad.Reader (ask, asks, local) as Reexports
import Control.Monad.Rec.Class (class MonadRec)
import Control.Monad.Trans.Class (lift)
import Control.Parallel (class Parallel, parallel, sequential)
import Data.Either (Either(..), either)
import Data.Maybe (Maybe, maybe)
import Data.Symbol (class IsSymbol)
import Data.Variant (Variant)
import Data.Variant as Variant
import Data.Variant.Internal (class VariantMatchCases)
import Effect (Effect)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Class (liftEffect) as Reexports
import Effect.Exception (Error)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Go.IO.Context (Context)
import Go.IO (IO, throwIO, try)
import Go.IO.Internal (ParIO)
import Go.OTel.Trace (class HasGoContext, class MonadTrace, errorFailure, goContextRef, onFailure, variantFailure)
import Prim.Row as Row
import Prim.RowList (class RowToList)
import Prim.RowList as RL
import Record as Record
import Type.Proxy (Proxy(..))

-- | Om on Go: reads `ctx`, fails with one of `err` or an exception, runs as `IO`.
newtype Mog ctx err a = Mog (ReaderT ctx (ExceptT (Variant (exception :: Error | err)) IO) a)

derive newtype instance Functor (Mog ctx err)
derive newtype instance Apply (Mog ctx err)
derive newtype instance Applicative (Mog ctx err)
derive newtype instance Bind (Mog ctx err)
derive newtype instance Monad (Mog ctx err)
derive newtype instance MonadRec (Mog ctx err)
derive newtype instance MonadAsk ctx (Mog ctx err)
derive newtype instance MonadReader ctx (Mog ctx err)
derive newtype instance MonadThrow (Variant (exception :: Error | err)) (Mog ctx err)
derive newtype instance MonadError (Variant (exception :: Error | err)) (Mog ctx err)

instance MonadEffect (Mog ctx err) where
  liftEffect effect = liftIO (liftEffect effect)

liftIO :: forall ctx err a. IO a -> Mog ctx err a
liftIO action = Mog (lift (lift action))

-- | Lifts an `Effect` or an `IO` into `Mog`, at the end of a line: `users.findByEmail email # mog`.
class LiftMog m where
  mog :: forall ctx err a. m a -> Mog ctx err a

instance LiftMog Effect where
  mog = liftEffect

instance LiftMog IO where
  mog = liftIO

runMog :: forall ctx err a. ctx -> Mog ctx err a -> IO (Either (Variant (exception :: Error | err)) a)
runMog context (Mog mog) = runExceptT (runReaderT mog context)

-- | Fails with the error a one-field record names: `throw { userNotFound: id }`.
throw
  :: forall error label value ctx err others a
   . SingleError error label value
  => Row.Cons label value others (exception :: Error | err)
  => Record error
  -> Mog ctx err a
throw error = throwError (Variant.inj (Proxy :: Proxy label) (errorValue error))

-- | Fails with the error when the condition holds: `throwWhen { titleEmpty: unit } (title == "")`.
throwWhen
  :: forall error label value ctx err others
   . SingleError error label value
  => Row.Cons label value others (exception :: Error | err)
  => Record error
  -> Boolean
  -> Mog ctx err Unit
throwWhen error condition = when condition (throw error)

-- | Fails with the error unless the condition holds.
throwUnless
  :: forall error label value ctx err others
   . SingleError error label value
  => Row.Cons label value others (exception :: Error | err)
  => Record error
  -> Boolean
  -> Mog ctx err Unit
throwUnless error condition = unless condition (throw error)

-- | The value of a `Just`, or fails with the error: `found # note { userNotFound: id }`.
note
  :: forall error label value ctx err others a
   . SingleError error label value
  => Row.Cons label value others (exception :: Error | err)
  => Record error
  -> Maybe a
  -> Mog ctx err a
note error = maybe (throw error) pure

-- | The value of a `Right`, or fails with the error the `Left` makes:
-- | `decoded # throwLeftAs \problem -> Variant.inj @"configInvalid" problem`.
throwLeftAs
  :: forall left right ctx err
   . (left -> Variant (exception :: Error | err))
  -> Either left right
  -> Mog ctx err right
throwLeftAs toError = either (throwError <<< toError) pure

-- | Handles every failure with a function of the whole variant.
handleErrors'
  :: forall ctx errIn errOut a
   . (Variant (exception :: Error | errIn) -> Mog ctx errOut a)
  -> Mog ctx errIn a
  -> Mog ctx errOut a
handleErrors' handle action = do
  context <- ask
  outcome <- runMog context action # liftIO
  either handle pure outcome

-- | Handles the errors a record of handlers names, one field per label, and lets every other one
-- | through, so the handled labels leave the error row:
-- |
-- | ```purescript
-- | register registration # handleErrors
-- |   { emailTaken: \email -> reject @"conflict" { error: "taken: " <> show email } }
-- | ```
handleErrors
  :: forall ctx errIn errOut a handlersList handlers handled
   . RowToList handlers handlersList
  => VariantMatchCases handlersList handled (Mog ctx errOut a)
  => Row.Union handled (exception :: Error | errOut) (exception :: Error | errIn)
  => Record handlers
  -> Mog ctx errIn a
  -> Mog ctx errOut a
handleErrors handlers = handleErrors' (Variant.onMatch handlers throwError)

-- | Handles the error the label names and lets every other one through:
-- | `findUser id # onError @"userNotFound" \_ -> pure Nothing`.
onError
  :: forall @label value ctx errIn errOut a
   . IsSymbol label
  => Row.Cons label value (exception :: Error | errOut) (exception :: Error | errIn)
  => (value -> Mog ctx errOut a)
  -> Mog ctx errIn a
  -> Mog ctx errOut a
onError handler = handleErrors' (Variant.on (Proxy :: Proxy label) handler throwError)

-- | Turns the error one label names into another: `mapError @"rowMissing" @"userNotFound" toUserId`.
mapError
  :: forall @from @to valueIn valueOut toOnly ctx errIn errMid errOut a
   . IsSymbol from
  => IsSymbol to
  => Row.Cons from valueIn (exception :: Error | errMid) (exception :: Error | errIn)
  => Row.Cons to valueOut (exception :: Error | errMid) (exception :: Error | errOut)
  => Row.Cons to valueOut () toOnly
  => Row.Union (exception :: Error | errMid) toOnly (exception :: Error | errOut)
  => (valueIn -> valueOut)
  -> Mog ctx errIn a
  -> Mog ctx errOut a
mapError convert = handleErrors' (Variant.on (Proxy :: Proxy from) renamed passedOn)
  where
  renamed value = throwError (Variant.inj (Proxy :: Proxy to) (convert value))
  passedOn = throwError <<< Variant.expand

-- | A record with exactly one field, whose label and value name an error.
class SingleError :: Row Type -> Symbol -> Type -> Constraint
class IsSymbol label <= SingleError error label value | error -> label value where
  errorValue :: Record error -> value

instance
  ( RowToList error (RL.Cons label value RL.Nil)
  , Row.Cons label value () error
  , IsSymbol label
  ) =>
  SingleError error label value where
  errorValue = Record.get (Proxy :: Proxy label)

-- | The capability that carries the Go context, and with it the current span.
type GO_CONTEXT r = (goContext :: Ref Context | r)

-- | `Mog` whose `<*>` runs both sides at the same time, each on a thread of its own, with the
-- | same context, as `ParIO` does for `IO`. When either side fails, the whole fails with the
-- | left one's failure; the other side still runs to its end.
newtype ParMog ctx err a = ParMog (ctx -> ParIO (Either (Variant (exception :: Error | err)) a))

instance Functor (ParMog ctx err) where
  map f (ParMog run) = ParMog \context -> map (map f) (run context)

instance Apply (ParMog ctx err) where
  apply (ParMog functions) (ParMog values) = ParMog \context ->
    apply <$> functions context <*> values context

instance Applicative (ParMog ctx err) where
  pure value = ParMog \_ -> pure (Right value)

instance Parallel (ParMog ctx err) (Mog ctx err) where
  parallel action = ParMog \context -> parallel (runMog context action)
  sequential (ParMog run) = do
    context <- ask
    outcome <- liftIO (sequential (run context))
    either throwError pure outcome

-- | The span a `Mog` runs in is the `Context` in its context's `goContext` field, which a handler
-- | gets from the request: `withSpan` and `@~` set it to the child span's context for their
-- | block and restore it afterwards. They record a failure in either channel, a variant of the
-- | error row or an exception the `IO` throws, and pass it on unchanged.
instance HasGoContext ctx => MonadTrace (Mog ctx err) where
  traceContext = asks goContextRef >>= \reference -> Ref.read reference # liftEffect
  localTraceContext traced action = do
    reference <- asks goContextRef
    previous <- Ref.read reference # liftEffect
    Ref.write traced reference # liftEffect
    result <- onFailure action \_ -> Ref.write previous reference
    Ref.write previous reference # liftEffect
    pure result
  onFailure action handler = do
    context <- ask
    outcome <- liftIO (try (runMog context action))
    case outcome of
      Left thrown -> liftIO (liftEffect (handler (errorFailure thrown)) *> throwIO thrown)
      Right (Left failure) -> liftEffect (handler (variantFailure failure)) *> throwError failure
      Right (Right value) -> pure value
