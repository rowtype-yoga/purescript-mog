-- | Structured logging in `Mog`, with the logger from the context, as yoga-pino-om does for Om.
-- |
-- | ```purescript
-- | logInfo "user registered" { user: user.id, email: user.email }
-- |
-- | withLogFields { user: userId } do
-- |   logInfo "publishing post" { title }      -- also carries user=…
-- | ```
-- |
-- | Every line names the trace and span it was written in (`trace_id`, `span_id`), so logs and
-- | traces find each other. Fields are a record; a domain newtype becomes a field once it has a
-- | `Loggable` instance (`derive newtype instance Loggable UserId`).
module Mog.Slog
  ( logDebug
  , logInfo
  , logWarn
  , logError
  , withLogFields
  , LOGGER
  ) where

import Prelude

import Control.Monad.Reader (ask, local)
import Go.Log.Slog (class LogRecord, Level(..), Logger)
import Go.Log.Slog as Slog
import Go.OTel.Slog (withCurrentTrace)
import Go.OTel.Trace (class HasGoContext)
import Mog (Mog)
import Type.Row (type (+))

-- | The capability the logging helpers read: the context's slog logger.
type LOGGER r = (logger :: Logger | r)

logDebug :: forall fields r err. HasGoContext { | LOGGER + r } => LogRecord fields => String -> { | fields } -> Mog { | LOGGER + r } err Unit
logDebug = logAt Debug

logInfo :: forall fields r err. HasGoContext { | LOGGER + r } => LogRecord fields => String -> { | fields } -> Mog { | LOGGER + r } err Unit
logInfo = logAt Info

logWarn :: forall fields r err. HasGoContext { | LOGGER + r } => LogRecord fields => String -> { | fields } -> Mog { | LOGGER + r } err Unit
logWarn = logAt Warn

logError :: forall fields r err. HasGoContext { | LOGGER + r } => LogRecord fields => String -> { | fields } -> Mog { | LOGGER + r } err Unit
logError = logAt Error

-- | Runs the action with the fields added to every line it logs.
withLogFields :: forall fields r err a. LogRecord fields => { | fields } -> Mog { | LOGGER + r } err a -> Mog { | LOGGER + r } err a
withLogFields fields = local \context -> context { logger = Slog.with fields context.logger }

logAt :: forall fields r err. HasGoContext { | LOGGER + r } => LogRecord fields => Level -> String -> { | fields } -> Mog { | LOGGER + r } err Unit
logAt level message fields = do
  { logger } <- ask
  traced <- withCurrentTrace logger
  Slog.log traced level message fields
