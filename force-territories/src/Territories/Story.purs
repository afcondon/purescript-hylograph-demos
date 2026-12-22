-- | The graph: who appears with whom in Les Misérables. 77 characters, 254
-- | links (Knuth's co-occurrence data, as d3's examples carry it).
module Territories.Story
  ( Story
  , Character(..)
  , Meeting
  , load
  , decode
  ) where

import Prelude

import Affjax.ResponseFormat as ResponseFormat
import Affjax.Web as Affjax
import Data.Argonaut.Core (Json)
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Effect.Aff (Aff)
import Hylograph.Graph.JSON.Diagnostics (decodeGraphChecked, printCheckFailure)

newtype Character = Character String

derive newtype instance Eq Character
derive newtype instance Ord Character
derive newtype instance Show Character

-- | Two characters who share a scene.
type Meeting = { source :: Character, target :: Character }

type Story =
  { characters :: Array Character
  , meetings :: Array Meeting
  }

load :: String -> Aff (Either String Story)
load url = Affjax.get ResponseFormat.json url <#> case _ of
  Left problem -> Left (Affjax.printError problem)
  Right response -> lmap (\problem -> url <> ": " <> problem) (decode response.body)

-- | Read the graph through `hylograph-graph-json`, the ecosystem's one
-- | contract for graphs coming in. The file is the plain d3 shape; its
-- | `group` is kept in each node's `attributes` and its `value` arrives
-- | as the link's `weight`, and this story needs neither.
-- |
-- | A meeting naming a character the file never declares, or a character
-- | declared twice, is refused rather than quietly dropped: either would
-- | put a meeting in the wrong place or in no place.
decode :: Json -> Either String Story
decode json = do
  graph <- lmap printCheckFailure (decodeGraphChecked json)
  pure
    { characters: graph.nodes <#> \node -> Character node.id
    , meetings: graph.links <#> \link -> { source: Character link.source, target: Character link.target }
    }
