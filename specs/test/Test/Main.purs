module Test.Main where

import Prelude

import Control.Parallel (parSequence_)
import Data.DateTime.Instant (diff)
import Data.Either (Either(..))
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Now (now)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Go.IO (threadDelay, toAff)
import Go.IO.Context (Context, background)
import Go.Log.Slog (Logger)
import Go.Log.Slog as Slog
import Go.OTel.Trace (withSpan)
import Data.Maybe (Maybe(..))
import Data.Variant (inj)
import Mog (Mog, ask, handleErrors, liftIO, mapError, note, onError, runMog, throw, throwLeftAs, throwWhen)
import Mog.Slog (logInfo, withLogFields)
import Test.Spec (describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner.Go (runSpecAndExitProcess)
import Test.LayerSpec as LayerSpec
import Test.PreludeSpec as PreludeSpec
import Type.Proxy (Proxy(..))

type Context' = { logger :: Logger, goContext :: Ref Context, greeting :: String }

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] do
  LayerSpec.spec
  PreludeSpec.spec
  describe "Mog" do
    it "reads its capabilities from the context" do
      result <- running (ask <#> _.greeting)
      result `shouldEqual` Right "moin"

    it "handles the error a label names and leaves the others" do
      handled <- running (throw { missing: 42 } # onError @"missing" \id -> pure ("no " <> show id))
      handled `shouldEqual` Right "no 42"
      passedOn <- running (throw { other: unit } # onError @"missing" (\(_ :: Int) -> pure "handled") # onError @"other" \_ -> pure "other")
      passedOn `shouldEqual` Right "other"

    it "handles the errors a record of handlers names" do
      handled <- running (throw { missing: 42 } # handleErrors { missing: \id -> pure ("no " <> show id), other: \(_ :: Unit) -> pure "other" })
      handled `shouldEqual` Right "no 42"

    it "renames one error into another" do
      renamed <- running (throw { missing: 42 } # mapError @"missing" @"absent" show # onError @"absent" \text -> pure ("absent " <> text))
      renamed `shouldEqual` Right "absent 42"

    it "throws on a condition, a Nothing or a Left" do
      skipped <- running (throwWhen { tooBig: 3 } false $> "fine" # onError @"tooBig" \_ -> pure "thrown")
      skipped `shouldEqual` Right "fine"
      thrown <- running (throwWhen { tooBig: 3 } true $> "fine" # onError @"tooBig" \size -> pure ("too big " <> show size))
      thrown `shouldEqual` Right "too big 3"
      found <- running (Nothing # note { missing: 7 } # onError @"missing" \id -> pure (id * 2))
      found `shouldEqual` Right 14
      fromLeft <- running (Left "bad" # throwLeftAs (inj (Proxy :: Proxy "invalid")) # onError @"invalid" \problem -> pure problem)
      fromLeft `shouldEqual` Right "bad"

    it "runs parallel work at the same time" do
      started <- liftEffect now
      _ <- running (parSequence_ [ pause, pause, pause ])
      finished <- liftEffect now
      diff finished started `shouldSatisfy` (_ < Milliseconds 250.0)

  describe "Mog.Slog" do
    it "logs with the context's logger inside a span and a field scope" do
      result <- running (withSpan "logging" {} (withLogFields { request: 7 } (logInfo "hello" { greeting: "moin" })))
      result `shouldEqual` Right unit
  where
  pause = threadDelay (Milliseconds 100.0) # liftIO

running :: forall a. Mog Context' () a -> Aff (Either String a)
running action = do
  context <- liftEffect do
    logger <- Slog.newLogger (Slog.defaultOptions { output = Slog.Stdout })
    goContext <- Ref.new background
    pure { logger, goContext, greeting: "moin" }
  runMog context action # toAff <#> case _ of
    Left _ -> Left "failed"
    Right value -> Right value
