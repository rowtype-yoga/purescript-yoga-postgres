-- EXPECT: GROUP BY must include selected column
module Test.CompileFail.GroupByMissingSelectedColumn where

import Prelude
import Data.Maybe (Maybe)
import Type.Function (type (#))
import Type.Proxy (Proxy(..))
import Yoga.Postgres.Schema

type Users = Table "users"
  ( id :: Int # PrimaryKey # AutoIncrement
  , name :: String
  , email :: String # Unique
  , age :: Maybe Int
  )

users :: Proxy Users
users = Proxy

bad = from users # select @"name, email" # groupBy @"name"
