module Test.LayerSpec (spec) where

import Prelude

import Data.Either (Either, either, isLeft)
import Data.Maybe (Maybe(..))
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Go.IO (toAff)
import Mog (Mog, ask, liftEffect, throw) as Mog
import Mog.Layer (MogLayer, layer, runLayers, scopedLayer, wireLayers)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

spec :: Spec Unit
spec = describe "Mog.Layer" do
  it "builds each layer after what it needs, and releases them last first" do
    journal <- newJournal
    let layers = wireLayers { server: serverLayer journal, database: databaseLayer journal, config: configLayer journal }
    outcome <- runLayers layers (Mog.ask <#> _.address) # toAff
    succeeded outcome `shouldEqual` Just "db:prod/server"
    entries journal >>= shouldEqual [ "acquire config", "acquire database", "acquire server", "release server", "release database" ]

  it "releases what was acquired when a later layer fails, and names the failure" do
    journal <- newJournal
    let failingServer = layer (Mog.throw { portTaken: 8080 }) :: MogLayer (database :: String) (portTaken :: Int) (address :: String)
    outcome <- runLayers (wireLayers { config: configLayer journal, database: databaseLayer journal, server: failingServer }) (pure unit :: Mog.Mog _ (portTaken :: Int) Unit) # toAff
    isLeft outcome `shouldEqual` true
    entries journal >>= shouldEqual [ "acquire config", "acquire database", "release database" ]

  it "releases everything when the program fails" do
    journal <- newJournal
    let layers = wireLayers { config: configLayer journal, database: databaseLayer journal, server: serverLayer journal }
    outcome <- runLayers layers (Mog.throw { crashed: unit } :: Mog.Mog _ (crashed :: Unit) Unit) # toAff
    isLeft outcome `shouldEqual` true
    entries journal >>= shouldEqual [ "acquire config", "acquire database", "acquire server", "release server", "release database" ]

  it "builds a layer two others need once" do
    journal <- newJournal
    let reader = layer (Mog.ask <#> \{ config } -> { reader: config <> "/reader" }) :: MogLayer (config :: String) () (reader :: String)
    let writer = layer (Mog.ask <#> \{ config } -> { writer: config <> "/writer" }) :: MogLayer (config :: String) () (writer :: String)
    outcome <- runLayers (wireLayers { reader, writer, config: configLayer journal }) (Mog.ask <#> \{ reader: r, writer: w } -> [ r, w ]) # toAff
    succeeded outcome `shouldEqual` Just [ "prod/reader", "prod/writer" ]
    entries journal >>= shouldEqual [ "acquire config" ]

  it "lets a test swap one layer" do
    journal <- newJournal
    let layers = { config: configLayer journal, database: databaseLayer journal, server: serverLayer journal }
    let inMemory = layer (pure { database: "memory" }) :: MogLayer () () (database :: String)
    outcome <- runLayers (wireLayers layers { database = inMemory }) (Mog.ask <#> _.address) # toAff
    succeeded outcome `shouldEqual` Just "memory/server"

type Journal = Ref (Array String)

newJournal :: Aff Journal
newJournal = liftEffect (Ref.new [])

entries :: Journal -> Aff (Array String)
entries journal = liftEffect (Ref.read journal)

write :: forall ctx err. Journal -> String -> Mog.Mog ctx err Unit
write journal entry = Ref.modify_ (_ <> [ entry ]) journal # Mog.liftEffect

configLayer :: Journal -> MogLayer () () (config :: String)
configLayer journal = layer do
  write journal "acquire config"
  pure { config: "prod" }

databaseLayer :: Journal -> MogLayer (config :: String) () (database :: String)
databaseLayer journal = scopedLayer acquire \_ -> write journal "release database"
  where
  acquire = do
    { config } <- Mog.ask
    write journal "acquire database"
    pure { database: "db:" <> config }

serverLayer :: Journal -> MogLayer (database :: String) () (address :: String)
serverLayer journal = scopedLayer acquire \_ -> write journal "release server"
  where
  acquire = do
    { database } <- Mog.ask
    write journal "acquire server"
    pure { address: database <> "/server" }

succeeded :: forall failure a. Either failure a -> Maybe a
succeeded = either (const Nothing) Just
