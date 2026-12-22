-- | Load Les Miserables graph with force-directed layout positions.
module Decomposition.ForceLayout
  ( loadMiserables
  ) where

import Prelude

import Affjax.ResponseFormat as ResponseFormat
import Affjax.Web as Affjax
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Codec.Argonaut as CA
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Map as Map
import Data.Maybe (Maybe, fromMaybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Class.Console as Console
import Hylograph.Graph.JSON (Direction(..), GraphJSON, NodeJSON, attribute)
import Hylograph.Graph.JSON.Adapters (toSimpleGraph)
import Hylograph.Graph.JSON.Diagnostics (parseGraphChecked, printCheckFailure)

import Decomposition.Graphs (ShowcaseGraph)

-- | What the layout needs of each node and link.
type LayoutInput =
  { nodes :: Array { id :: String, group :: Number }
  , links :: Array { source :: String, target :: String }
  }

type Placed = { id :: String, x :: Number, y :: Number }

foreign import layoutImpl :: LayoutInput -> Number -> Number -> Effect (Array Placed)

url :: String
url = "./data/miserables.json"

-- | Load miserables.json and compute force layout positions.
-- |
-- | The file is read through `hylograph-graph-json`, checked as it is
-- | decoded. A link naming a node the file never declares, or a node
-- | declared twice, refuses the whole graph, and says so in the console,
-- | rather than being quietly dropped.
loadMiserables :: Aff (Either String ShowcaseGraph)
loadMiserables = do
  response <- Affjax.get ResponseFormat.string url
  case response of
    Left problem -> refuse (Affjax.printError problem)
    Right { body } -> case lmap printCheckFailure (parseGraphChecked body) of
      Left problem -> refuse problem
      Right graph -> Right <$> liftEffect (showcase graph)
  where
  refuse problem = do
    let message = url <> ": " <> problem
    Console.error message
    pure (Left message)

showcase :: GraphJSON -> Effect ShowcaseGraph
showcase graph = do
  for_ graph.nodes \node -> case group node of
    Left problem -> Console.warn (url <> ": " <> node.id <> " joins group 0, its group is unreadable: " <> problem)
    Right _ -> pure unit
  placed <- layoutImpl
    { nodes: graph.nodes <#> \node -> { id: node.id, group: groupOf node }
    , links: graph.links <#> \link -> { source: link.source, target: link.target }
    }
    900.0
    320.0
  pure
    -- Co-appearance runs both ways, which the d3 file does not state:
    -- the decomposition needs every edge in both directions.
    { graph: toSimpleGraph graph { directed = Undirected }
    , positions: Map.fromFoldable (placed <#> \p -> Tuple p.id { x: p.x, y: p.y })
    , title: "Les Miserables"
    , description: show (Array.length graph.nodes) <> " characters, "
        <> show (Array.length graph.links) <> " co-appearance links — force-directed layout"
    }

-- | The d3 file's `group`, which the decoder keeps in `attributes`.
group :: NodeJSON -> Either String (Maybe Number)
group = attribute CA.number "group"

-- | A node with no readable `group` joins group 0 (`showcase` warns of an
-- | unreadable one).
groupOf :: NodeJSON -> Number
groupOf node = case group node of
  Right found -> fromMaybe 0.0 found
  Left _ -> 0.0
