# Mog

Om on Go. A `Mog ctx err a` reads its capabilities from a context record, fails with named errors
in a variant, and runs as Go's `IO`, so its parallel parts run on goroutines. yoga-http-mog's
handlers and prospero-go's resolvers are `Mog`s.

| Package | Module | What it is |
| --- | --- | --- |
| `mog` | `Mog` | the type, its instances, `runMog`, `mog` (lifts an `Effect` or an `IO`: `action # mog`), and yoga-om's error handlers: `throw`, `throwWhen`, `throwUnless`, `note`, `throwLeftAs`, `handleErrors`, `onError`, `mapError`, `handleErrors'` |
| `mog-slog` | `Mog.Slog` | `logInfo`, `logDebug`, `logWarn`, `logError` with the logger from the context and the trace ids added, and `withLogFields` |
| `mog-layer` | `Mog.Layer` | layers as ZIO's ZLayer: `layer`, `scopedLayer`, `wireLayers` (built in the order their needs ask for, each once; a missing or doubly provided capability is a compile error), `runLayers` (releases last first, however the program ends) |
| `mog-prelude` | `Mog.Prelude` | one import for a service module: Prelude, all of the above, `withSpan`, metrics, `Loggable` and `ToAttributeValue` for deriving, `Maybe`, `Either`, `/\`, `Ref`, `Context` and `+` |

```purescript
import Mog.Prelude

type USERS r = (users :: UserRepository | r)
type USER_NOT_FOUND r = (userNotFound :: UserId | r)

findUser :: forall r err. UserId -> Mog { | USERS + LOGGER + GO_CONTEXT + r } (USER_NOT_FOUND + err) User
findUser id = do
  { users } <- ask
  user <- users.findById id # mog >>= note { userNotFound: id }
  logInfo "user found" { user: id }
  pure user

-- the caller decides what a missing user means
user <- findUser id # handleErrors { userNotFound: \_ -> reject @"notFound" { error: "no such user" } }
```

Errors are one-field records, `throw { userNotFound: id }`, and handlers a record with a field per
label; the labels a handler covers leave the error row, the others stay. `onError @"label"`
handles one, `mapError @"from" @"to"` renames one.

Capabilities and errors get row aliases where they're defined, `LOGGER` and `GO_CONTEXT` here,
and signatures add them up with `+`.

A context with `goContext :: Ref Context` carries the Go context and the current span: `withSpan`
sets it for its block, and `Mog.Slog` puts its trace and span ids on every line.

```bash
./test.sh      # IRIS=<googoo>
```

## Layers

```purescript
databaseLayer :: MogLayer (CONFIG + LOGGER + GO_CONTEXT + ()) () (DATABASE + ())
databaseLayer = scopedLayer openDatabase \{ database } -> do
  SQL.close database >>= orThrow # mog
  logInfo "database closed" {}

main = launchIO_ do
  outcome <- runLayers (wireLayers { config: configLayer, goContext: backgroundContextLayer, logging: loggingLayer, database: databaseLayer }) serve
  ...
```

A test swaps a layer with a record update: `wireLayers (layers { database = inMemoryDatabase })`.
