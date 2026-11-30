-- | The flare hierarchy (252 nodes), read from JSON.
module Isometric.Flare
  ( Flare(..)
  , load
  ) where

import Prelude

import Affjax.ResponseFormat as ResponseFormat
import Affjax.Web as Affjax
import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Either (Either(..), note)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Traversable (traverse)
import Effect.Aff (Aff)
import Foreign.Object as Object

-- | A node: its path from the root ("flare.vis.Legend", its key), its own
-- | name, a leaf's size, and its children.
newtype Flare = Flare
  { path :: String
  , name :: String
  , size :: Number
  , children :: Array Flare
  }

load :: String -> Aff (Either String Flare)
load url = Affjax.get ResponseFormat.json url <#> case _ of
  Left problem -> Left (Affjax.printError problem)
  Right response -> note ("not a hierarchy: " <> url) (decode "" response.body)

decode :: String -> Json -> Maybe Flare
decode prefix json = do
  object <- Json.toObject json
  name <- Object.lookup "name" object >>= Json.toString
  let path = prefix <> name
  children <- case Object.lookup "children" object >>= Json.toArray of
    Nothing -> Just []
    Just array -> traverse (decode (path <> ".")) array
  pure $ Flare
    { path
    , name
    , size: fromMaybe 0.0 (Object.lookup "value" object >>= Json.toNumber)
    , children
    }
