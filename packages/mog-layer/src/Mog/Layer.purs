-- | Layers: how a service builds what it runs on, as ZIO's ZLayer does for Scala.
-- |
-- | A layer needs some capabilities, can fail in named ways, and provides others:
-- |
-- | ```purescript
-- | loggingLayer :: MogLayer (config :: Config) () (logger :: Logger)
-- | loggingLayer = layer do
-- |   { config } <- ask
-- |   logger <- Slog.newLogger (optionsFor config.logging) # liftEffect
-- |   pure { logger }
-- |
-- | databaseLayer :: MogLayer (config :: Config, logger :: Logger, goContext :: Ref Context) () (database :: Database)
-- | databaseLayer = scopedLayer openDatabase \{ database } -> do
-- |   SQL.close database # liftIO
-- |   logInfo "database closed" {}
-- | ```
-- |
-- | `wireLayers` puts a record of layers together in the order their needs ask for, each built
-- | once, and the compiler names a need no layer meets, or a capability two layers provide.
-- | `runLayers` builds them, runs the program with what they provide, and releases what the
-- | scoped ones acquired, last first, whether the program ends, fails or is stopped.
-- |
-- | ```purescript
-- | main = launchIO_ do
-- |   outcome <- runLayers (wireLayers { config: configLayer, logging: loggingLayer, database: databaseLayer }) serve
-- |   ...
-- | ```
-- |
-- | A test swaps one layer with a record update:
-- | `wireLayers (serviceLayers { repositories = inMemoryRepositories })`.
module Mog.Layer
  ( MogLayer
  , layer
  , scopedLayer
  , wireLayers
  , runLayers
  , backgroundContextLayer
  , class WireLayers
  , wireRemaining
  , class FindReady
  , class FindReadyDispatch
  , class AllLabelsIn
  , class HasLabel
  , class ProvidedOnce
  , class ProvidedOnceDispatch
  ) where

import Prelude

import Control.Monad.Error.Class (throwError)
import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (foldM)
import Data.Maybe (Maybe(..), maybe)
import Data.Symbol (class IsSymbol)
import Data.Variant (Variant)
import Data.Variant as Variant
import Effect.Class (liftEffect)
import Effect.Exception (Error)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Go.IO (IO, throwIO, try)
import Go.IO.Context (Context, background)
import Mog (Mog, ask, liftIO, runMog)
import Prim.Boolean (False, True)
import Prim.Row as Row
import Prim.RowList (class RowToList, Cons, Nil, RowList)
import Prim.TypeError (class Fail, Above, Beside, Quote, QuoteLabel, Text)
import Type.RowList (class ListToRow)
import Record as Record
import Record.Studio (class Keys, shrink)
import Type.Data.Boolean (class And)
import Type.Proxy (Proxy(..))

-- | A layer that needs `req`, may fail with `err`, and provides `prov`.
newtype MogLayer :: Row Type -> Row Type -> Row Type -> Type
newtype MogLayer req err prov = MogLayer (Scope -> Mog { | req } err { | prov })

-- | Where the releases of the scoped layers wait until `runLayers` is done.
newtype Scope = Scope (Ref (Array (IO Unit)))

-- | A layer built by a `Mog` that reads its needs from the context.
layer :: forall req err prov. Mog { | req } err { | prov } -> MogLayer req err prov
layer build = MogLayer \_ -> build

-- | A layer that acquires something and releases it when `runLayers` is done, after the layers
-- | built after it have released theirs. The release runs with the layer's needs as its
-- | context, so it can log.
scopedLayer
  :: forall req err prov
   . Mog { | req } err { | prov }
  -> ({ | prov } -> Mog { | req } () Unit)
  -> MogLayer req err prov
scopedLayer acquire release = MogLayer \(Scope releases) -> do
  provided <- acquire
  needs <- ask
  Ref.modify_ (_ <> [ releasing needs provided ]) releases # liftEffect
  pure provided
  where
  releasing needs provided = runMog needs (release provided) >>= either rethrow pure
  rethrow = Variant.on (Proxy :: Proxy "exception") throwIO Variant.case_

-- | The Go context the other layers and the program run under: `background`, which a layer
-- | that cancels on a signal can replace.
backgroundContextLayer :: MogLayer () () (goContext :: Ref Context)
backgroundContextLayer = layer do
  goContext <- Ref.new background # liftEffect
  pure { goContext }

-- | Builds the layers, runs the program with what they provide, and releases what they
-- | acquired, last acquired first, however the program ends. A failure in a release doesn't
-- | stop the others; the first one is rethrown once all have run.
runLayers
  :: forall layerErr extra err prov a
   . Row.Union layerErr extra err
  => MogLayer () layerErr prov
  -> Mog { | prov } err a
  -> IO (Either (Variant (exception :: Error | err)) a)
runLayers (MogLayer build) program = do
  releases <- Ref.new [] # liftEffect
  outcome <- try (runMog {} (expandErrors (build (Scope releases)) >>= \provided -> within provided program))
  released <- Ref.read releases # liftEffect
  firstFailure <- foldM releaseOne Nothing (Array.reverse released)
  maybe (pure unit) throwIO firstFailure
  either throwIO pure outcome
  where
  releaseOne failure release = try release <#> either (\problem -> Just (maybe problem identity failure)) (const failure)

-- | What a layer provides, built in the scope.
buildIn :: forall req err prov. Scope -> MogLayer req err prov -> Mog { | req } err { | prov }
buildIn scope (MogLayer build) = build scope

-- | Runs an action with another context, keeping its failures.
within :: forall ctx inner err a. inner -> Mog inner err a -> Mog ctx err a
within context action = runMog context action # liftIO >>= either throwError pure

-- | Wires a record of layers: each is built once, after the layers that provide what it needs.
wireLayers
  :: forall layers remaining err prov
   . RowToList layers remaining
  => WireLayers remaining layers () () err prov
  => { | layers }
  -> MogLayer () err prov
wireLayers layers = wireRemaining (Proxy :: Proxy remaining) layers nothingYet
  where
  nothingYet :: MogLayer () () ()
  nothingYet = MogLayer \_ -> pure {}

-- | Adds the remaining layers to what is wired so far, one whose needs are met at a time.
class WireLayers (remaining :: RowList Type) (layers :: Row Type) (errSoFar :: Row Type) (providedSoFar :: Row Type) (err :: Row Type) (prov :: Row Type) | remaining layers errSoFar providedSoFar -> err prov where
  wireRemaining :: Proxy remaining -> { | layers } -> MogLayer () errSoFar providedSoFar -> MogLayer () err prov

instance WireLayers Nil layers err prov err prov where
  wireRemaining _ _ wired = wired

else instance
  ( RowToList providedSoFar providedList
  , RowToList layers allLayers
  , FindReady remaining providedList allLayers name (MogLayer req nextErr nextProv) rest
  , IsSymbol name
  , Row.Cons name (MogLayer req nextErr nextProv) others layers
  , Row.Union req unused providedSoFar
  , Keys req
  , RowToList nextProv nextList
  , ProvidedOnce nextList providedList
  , Row.Union errSoFar nextErr errBoth
  , Row.Nub errBoth errMerged
  , Row.Union errSoFar _moreErr errMerged
  , Row.Union nextErr _otherErr errMerged
  , Row.Union providedSoFar nextProv providedBoth
  , Row.Nub providedBoth providedBoth
  , WireLayers rest layers errMerged providedBoth err prov
  ) =>
  WireLayers remaining layers errSoFar providedSoFar err prov where
  wireRemaining _ layers (MogLayer wiredSoFar) = wireRemaining (Proxy :: Proxy rest) layers withNext
    where
    next :: MogLayer req nextErr nextProv
    next = Record.get (Proxy :: Proxy name) layers

    withNext :: MogLayer () errMerged providedBoth
    withNext = MogLayer \scope -> do
      provided <- wiredSoFar scope # expandErrors
      added <- within (shrink provided :: { | req }) (buildIn scope next # expandErrors)
      pure (Record.merge provided added)

expandErrors
  :: forall ctx small big extra a
   . Row.Union small extra big
  => Mog ctx small a
  -> Mog ctx big a
expandErrors action = do
  context <- ask
  runMog context action # liftIO >>= either (throwError <<< Variant.expand) pure

-- | The first of the candidate layers whose needs are all provided.
class FindReady (candidates :: RowList Type) (provided :: RowList Type) (allLayers :: RowList Type) (name :: Symbol) (found :: Type) (rest :: RowList Type) | candidates provided allLayers -> name found rest

instance
  ( ListToRow provided providedRow
  , Fail (Above (Text "A layer needs something no layer provides.") (Beside (Text "What the layers built so far provide: ") (Quote providedRow)))
  ) =>
  FindReady Nil provided allLayers name found rest

else instance
  ( RowToList req needs
  , AllLabelsIn needs provided ready
  , FindReadyDispatch ready name (MogLayer req err prov) tail provided allLayers foundName found rest
  ) =>
  FindReady (Cons name (MogLayer req err prov) tail) provided allLayers foundName found rest

class FindReadyDispatch (ready :: Boolean) (name :: Symbol) (candidate :: Type) (tail :: RowList Type) (provided :: RowList Type) (allLayers :: RowList Type) (foundName :: Symbol) (found :: Type) (rest :: RowList Type) | ready name candidate tail provided allLayers -> foundName found rest

instance FindReadyDispatch True name candidate tail provided allLayers name candidate tail

else instance
  FindReady tail provided allLayers foundName found rest =>
  FindReadyDispatch False name candidate tail provided allLayers foundName found (Cons name candidate rest)

class AllLabelsIn (needles :: RowList Type) (haystack :: RowList Type) (result :: Boolean) | needles haystack -> result

instance AllLabelsIn Nil haystack True

instance
  ( HasLabel label haystack found
  , AllLabelsIn tail haystack tailResult
  , And found tailResult result
  ) =>
  AllLabelsIn (Cons label ty tail) haystack result

class HasLabel (label :: Symbol) (list :: RowList Type) (result :: Boolean) | label list -> result

instance HasLabel label Nil False
instance HasLabel label (Cons label ty tail) True
else instance HasLabel label tail result => HasLabel label (Cons other ty tail) result

-- | Each capability is provided by one layer only.
class ProvidedOnce (labels :: RowList Type) (provided :: RowList Type)

instance ProvidedOnce Nil provided

instance
  ( HasLabel label provided already
  , ProvidedOnceDispatch already label
  , ProvidedOnce tail provided
  ) =>
  ProvidedOnce (Cons label ty tail) provided

class ProvidedOnceDispatch (already :: Boolean) (label :: Symbol)

instance ProvidedOnceDispatch False label

instance Fail (Beside (Text "Two layers provide ") (QuoteLabel label)) => ProvidedOnceDispatch True label
