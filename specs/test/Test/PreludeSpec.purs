module Test.PreludeSpec (spec) where

import Mog.Prelude

import Effect.Aff (Aff)
import Go.IO (toAff)
import Go.IO.Context (background)
import Go.Log.Slog as Slog
import Effect.Ref as Ref
import Mog (runMog)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

newtype Email = Email String

derive instance Newtype Email _
derive newtype instance Loggable Email
derive newtype instance ToAttributeValue Email
derive newtype instance Show Email

type EMAIL_TAKEN r = (emailTaken :: Email | r)

type Context' = { | LOGGER + GO_CONTEXT + () }

register :: forall r err. Email -> Mog { | LOGGER + GO_CONTEXT + r } (EMAIL_TAKEN + err) String
register email = withSpan "register" { email } do
  throwWhen { emailTaken: email } (show email == "\"taken\"")
  _ <- Ref.new 0 # mog
  logInfo "registered" { email }
  pure "welcome"

spec :: Spec Unit
spec = describe "Mog.Prelude" do
  it "is the only import a service module needs" do
    welcomed <- running (register (Email "new") # handleErrors { emailTaken: \_ -> pure "taken" })
    welcomed `shouldEqual` Right "welcome"
    refused <- running (register (Email "taken") # handleErrors { emailTaken: \_ -> pure "taken" })
    refused `shouldEqual` Right "taken"

running :: forall a. Mog Context' () a -> Aff (Either String a)
running action = do
  context <- liftEffect do
    logger <- Slog.newLogger (Slog.defaultOptions { output = Slog.Stdout })
    goContext <- Ref.new background
    pure { logger, goContext }
  runMog context action # toAff <#> either (const (Left "failed")) Right
