-- | `Mog`: Om on Go. A computation that reads its capabilities from a context record, fails with
-- | named errors in a variant, and runs as Go's `IO`, so its parallel parts run on goroutines.
-- |
-- | ```purescript
-- | findUser :: forall r err. UserId -> Mog { users :: UserRepository | r } (userNotFound :: UserId | err) User
-- | findUser id = do
-- |   { users } <- ask
-- |   users.findById id # liftIO >>= maybe (throw @"userNotFound" id) pure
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
  , throw
  , catch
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
import Data.Symbol (class IsSymbol)
import Data.Variant (Variant)
import Data.Variant as Variant
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Class (liftEffect) as Reexports
import Effect.Exception (Error)
import Effect.Ref as Ref
import Go.IO (IO, throwIO, try)
import Go.IO.Internal (ParIO)
import Go.OTel.Trace (class HasGoContext, class MonadTrace, errorFailure, goContextRef, onFailure, variantFailure)
import Prim.Row as Row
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

runMog :: forall ctx err a. ctx -> Mog ctx err a -> IO (Either (Variant (exception :: Error | err)) a)
runMog context (Mog mog) = runExceptT (runReaderT mog context)

-- | Fails with the error named by the label: `throw @"userNotFound" id`.
throw
  :: forall @label value ctx err others a
   . IsSymbol label
  => Row.Cons label value others (exception :: Error | err)
  => value
  -> Mog ctx err a
throw value = throwError (Variant.inj (Proxy :: Proxy label) value)

-- | Handles the error named by the label and lets every other one through, so the label leaves
-- | the error row: `findUser id # catch @"userNotFound" \_ -> pure Nothing`.
catch
  :: forall @label value ctx err errWith a
   . IsSymbol label
  => Row.Cons label value (exception :: Error | err) (exception :: Error | errWith)
  => (value -> Mog ctx err a)
  -> Mog ctx errWith a
  -> Mog ctx err a
catch handler action = do
  context <- ask
  outcome <- runMog context action # liftIO
  case outcome of
    Right result -> pure result
    Left failure -> failure # Variant.on (Proxy :: Proxy label) handler throwError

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
