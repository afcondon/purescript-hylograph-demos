-- | The graph: which module of `hylograph-selection` imports which (the
-- | modules that import or are imported by another, and the imports between
-- | them), read from the PureScript compiler's output by
-- | `extract-imports.mjs` into `data/imports.json`.
-- |
-- | (The workspace Makefile was the first choice. The `baskerville-make`
-- | demo's parser reads it without trouble, and finds one dependency in it:
-- | `all: polyglot`. That is not a graph.)
-- |
-- | An import is a dependency, and imports cannot be circular, so this is a
-- | directed acyclic graph: there is a way of drawing it in which every
-- | module is above everything it imports.
module Downhill.Graph
  ( Graph
  , Module
  , load
  , decode
  ) where

import Prelude

import Affjax.ResponseFormat as ResponseFormat
import Affjax.Web as Affjax
import Data.Argonaut.Core (Json)
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Codec.Argonaut as CA
import Data.Either (Either(..), note)
import Data.Graph.Types (NodeId(..))
import Data.Maybe (fromMaybe)
import Data.String (Pattern(..))
import Data.String as String
import Effect.Aff (Aff)
import Hylograph.Graph.JSON (metadataValue)
import Hylograph.Graph.JSON.Adapters (isolatedNodes)
import Hylograph.Graph.JSON.Diagnostics (decodeGraphChecked, printCheckFailure)
import Hylograph.Graph.JSON.Sim (resolveLinks)

type Module =
  { name :: String -- in full: Hylograph.HATS.InterpreterTick
  , short :: String -- without the library's first word: HATS.InterpreterTick
  , family :: Int -- modules that share their next word share a family
  }

-- | `source` imports `target`, by their places in `modules`.
type Graph =
  { library :: String
  , modules :: Array Module
  , imports :: Array { source :: Int, target :: Int }
  }

load :: String -> Aff (Either String Graph)
load url = Affjax.get ResponseFormat.json url <#> case _ of
  Left problem -> Left (Affjax.printError problem)
  Right response -> lmap (\problem -> url <> ": " <> problem) (decode response.body)

-- | The file is in `hylograph-graph-json`'s shape, which `extract-imports.mjs`
-- | writes, and is read checked: an import naming a module the file never
-- | declares, or a module declared twice, refuses the graph rather than
-- | being quietly dropped.
-- |
-- | The imports are resolved against the modules that have one, not against
-- | every module the file declares, because `modules` (whose places the
-- | imports are given by) leaves the lonely ones out. No import can fail to
-- | resolve there: the check has already refused a dangling one, and a
-- | lonely module is by definition one no import names. So nothing is
-- | dropped, and there is no second check to make.
decode :: Json -> Either String Graph
decode json = do
  graph <- lmap printCheckFailure (decodeGraphChecked json)
  library <- lmap ("the metadata's library: " <> _) (metadataValue CA.string "library" graph)
    >>= note "no library named in the metadata"
  let
    -- Only the modules that import or are imported by another of the
    -- library's: the rest are not in the graph.
    lonely = isolatedNodes graph
    names = Array.filter (\name -> not (Array.elem name lonely)) (_.id <$> graph.nodes)
    resolved = resolveLinks (NodeId <$> names) graph.links
    words name = String.split (Pattern ".") name
    familyOf name = fromMaybe "" (Array.index (words name) 1)
    families = Array.nub (familyOf <$> names)
    modules = names <#> \name ->
      { name
      , short: String.joinWith "." (Array.drop 1 (words name))
      , family: fromMaybe 0 (Array.elemIndex (familyOf name) families)
      }
  pure
    { library
    , modules
    , imports: resolved.links <#> \link -> { source: link.source, target: link.target }
    }
