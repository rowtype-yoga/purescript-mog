-- | One import for a Mog service module: Prelude, the `Mog` monad and its error handlers, logging,
-- | layers, tracing and metrics, and the everyday types. A file starts with
-- |
-- | ```purescript
-- | import Mog.Prelude
-- | ```
-- |
-- | and reads like the business logic it holds:
-- |
-- | ```purescript
-- | register :: forall r err. Registration -> Mog { | USERS + LOGGER + r } (EMAIL_TAKEN + err) User
-- | register registration = withSpan "register user" { email: registration.email } do
-- |   { users } <- ask
-- |   taken <- users.findByEmail registration.email # liftIO
-- |   throwWhen { emailTaken: registration.email } (isJust taken)
-- |   ...
-- | ```
-- |
-- | Metrics' `add` stays out, as it would hide Prelude's; use `increment`, or import
-- | `Go.OTel.Metric (add)` qualified.
module Mog.Prelude
  ( module Prelude
  , module Exports
  ) where

import Prelude

import Data.Either (Either(..), either, isLeft, isRight) as Exports
import Data.Foldable (for_, traverse_) as Exports
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe) as Exports
import Data.Newtype (class Newtype) as Exports
import Data.Traversable (for, traverse) as Exports
import Data.Tuple.Nested (type (/\), (/\)) as Exports
import Effect (Effect) as Exports
import Effect.Ref (Ref) as Exports
import Go.IO (IO) as Exports
import Go.IO.Context (Context) as Exports
import Go.Log.Slog (class Loggable, Logger) as Exports
import Go.OTel (class ToAttributeValue) as Exports
import Go.OTel.Metric (Counter, Gauge, Histogram, UpDownCounter, counter, gauge, histogram, increment, record, upDownCounter) as Exports
import Go.OTel.Trace ((@~), withSpan) as Exports
import Mog (class LiftMog, GO_CONTEXT, Mog, ask, asks, handleErrors, handleErrors', liftEffect, liftIO, local, mog, mapError, note, onError, throw, throwLeftAs, throwUnless, throwWhen) as Exports
import Mog.Layer (MogLayer, backgroundContextLayer, layer, runLayers, scopedLayer, wireLayers) as Exports
import Mog.Slog (LOGGER, logDebug, logError, logInfo, logWarn, withLogFields) as Exports
import Type.Row (type (+)) as Exports
