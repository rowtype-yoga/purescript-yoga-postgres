module Test.Postgres.GoMain where

import Prelude

import Effect (Effect)
import Effect.Aff (launchAff_)
import Test.Postgres.Main as Main
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner (runSpec)

-- | The specs on Go, against the Postgres of docker-compose.test.yml, which has to be up:
-- | `docker compose -f docker-compose.test.yml up -d --wait`.
main :: Effect Unit
main = launchAff_ (runSpec [ consoleReporter ] Main.spec)
