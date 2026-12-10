# Mog

Om on Go. A `Mog ctx err a` reads its capabilities from a context record, fails with named errors
in a variant, and runs as Go's `IO`, so its parallel parts run on goroutines. yoga-go-http-om's
handlers and prospero-go's resolvers are `Mog`s.

| Package | Module | What it is |
| --- | --- | --- |
| `mog` | `Mog` | the type, its instances, `throw @"label"`, `catch @"label"`, `runMog`, `liftIO` |
| `mog-slog` | `Mog.Slog` | `logInfo`, `logDebug`, `logWarn`, `logError` with the logger from the context and the trace ids added, and `withLogFields` |
| `mog-layer` | `Mog.Layer` | layers as ZIO's ZLayer: `layer`, `scopedLayer`, `wireLayers` (built in the order their needs ask for, each once; a missing or doubly provided capability is a compile error), `runLayers` (releases last first, however the program ends) |

```purescript
findUser :: forall r err. UserId -> Mog { users :: UserRepository, logger :: Logger, goContext :: Ref Context | r } (userNotFound :: UserId | err) User
findUser id = do
  { users } <- ask
  found <- users.findById id # liftIO
  case found of
    Nothing -> throw @"userNotFound" id
    Just user -> do
      logInfo "user found" { user: id }
      pure user

-- the caller decides what a missing user means
user <- findUser id # catch @"userNotFound" \_ -> reject @"notFound" { error: "no such user" }
```

A context with `goContext :: Ref Context` carries the Go context and the current span: `withSpan`
sets it for its block, and `Mog.Slog` puts its trace and span ids on every line.

```bash
./test.sh      # IRIS=<googoo> IRIS_GO=<iris-go checkout>
```

## Layers

```purescript
databaseLayer :: MogLayer (config :: Config, logger :: Logger, goContext :: Ref Context) () (database :: Database)
databaseLayer = scopedLayer openDatabase \{ database } -> do
  SQL.close database >>= orThrow # liftIO
  logInfo "database closed" {}

main = launchIO_ do
  outcome <- runLayers (wireLayers { config: configLayer, goContext: backgroundContextLayer, logging: loggingLayer, database: databaseLayer }) serve
  ...
```

A test swaps a layer with a record update: `wireLayers (layers { database = inMemoryDatabase })`.
