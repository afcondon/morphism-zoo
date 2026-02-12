module Zoo.Main where

import Prelude

import Effect (Effect)
import Effect.Aff (launchAff_)
import Halogen.Aff as HA
import Halogen.VDom.Driver (runUI)
import Zoo.Component as Zoo

main :: Effect Unit
main = launchAff_ do
  body <- HA.awaitBody
  _ <- runUI Zoo.component unit body
  pure unit
