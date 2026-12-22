-- | One decoded graph, drawn by the force simulation.
-- |
-- | The path is the library's: `toSimIn` gives nodes seeded on a spiral
-- | and links resolved from string ids to indices. Line width follows the
-- | square root of each link's `weight` (Les Mis weights, read from D3's
-- | `value`, run 1 to 31); a node's colour follows its `group` attribute
-- | where it has one; the findings are marked on the drawing (red for a
-- | duplicated id, hollow for a node nothing touches, a ring for a self
-- | loop). Dangling links resolve to nothing, so they are listed, not
-- | drawn.
module GraphJson.Drawing
  ( stage
  , draw
  , width
  , height
  ) where

import Prelude

import Data.Array as Array
import Data.Codec.Argonaut as CA
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (sqrt)
import DataViz.Layout.Pattern.Types (viewport)
import Effect (Effect)
import Effect.Console as Console
import Hylograph.ForceEngine.Simulation as Sim
import Hylograph.ForceEngine.Types (ForceSpec(..), defaultCenter, defaultCollide, defaultLink, defaultManyBody)
import Hylograph.Graph.JSON (GraphJSON, NodeJSON, attribute)
import Hylograph.Graph.JSON.Diagnostics (Report)
import Hylograph.Graph.JSON.Sim (DefaultNode, toSimIn)
import Hylograph.HATS (ElementType(..), Tree, elem, forEach, staticNum, staticStr, thunkedNum)
import Hylograph.HATS.Friendly as F
import Hylograph.HATS.InterpreterTick (rerender)
import Hylograph.Scale.ColorSchemes (schemeTableau10At)

width :: Number
width = 560.0

height :: Number
height = 400.0

ink :: String
ink = "#14181A"

red :: String
red = "#C8372D"

plate :: String
plate = "#FBFCFA"

-- | The empty SVG a panel's drawing goes into. The tick handler redraws
-- | the three groups inside it.
stage :: String -> Tree
stage slug =
  elem SVG
    [ F.class_ "drawing"
    , F.viewBox 0.0 0.0 width height
    , F.preserveAspectRatio "xMidYMid meet"
    ]
    [ elem Group [ F.attr "id" (slug <> "-links") ] []
    , elem Group [ F.attr "id" (slug <> "-loops") ] []
    , elem Group [ F.attr "id" (slug <> "-nodes") ] []
    , elem Group [ F.attr "id" (slug <> "-labels") ] []
    ]

-- | How each node is marked, by index: what was found about it first
-- | (`duplicates` from the simulation graph, `isolated` from the report),
-- | then its group, then plain ink.
type Mark = { fill :: String, stroke :: String }

marks :: { duplicates :: Array String, isolated :: Array String } -> GraphJSON -> Array Mark
marks found graph = map markOf graph.nodes
  where
  markOf node
    | Array.elem node.id found.duplicates = { fill: red, stroke: plate }
    | Array.elem node.id found.isolated = { fill: plate, stroke: ink }
    | otherwise = { fill: fromMaybe ink (groupColour node), stroke: plate }

-- | The `group` a plain D3 file puts on its nodes arrives in `attributes`.
group :: NodeJSON -> Either String (Maybe Number)
group = attribute CA.number "group"

-- | A node with no readable `group` is drawn in ink (`draw` warns of an
-- | unreadable one).
groupColour :: NodeJSON -> Maybe String
groupColour node = case group node of
  Right found -> schemeTableau10At <<< Int.floor <$> found
  Left _ -> Nothing

-- | Start the simulation for one panel and redraw it on every tick.
draw :: String -> Report -> Effect Unit
draw slug report = do
  let graph = report.graph
  for_ graph.nodes \node -> case group node of
    Left problem -> Console.warn (slug <> ": " <> node.id <> " is drawn in ink, its group is unreadable: " <> problem)
    Right _ -> pure unit
  let
    sim = toSimIn (viewport width height) graph
    crowded = Array.length sim.nodes > 30
    looks = marks { duplicates: sim.duplicates, isolated: report.isolated } graph
  s <- Sim.create Sim.defaultConfig
  Sim.setNodes sim.nodes s
  Sim.setLinks sim.links s
  Sim.addForce (Link "link" defaultLink { distance = if crowded then 26.0 else 70.0, strength = 0.5 }) s
  Sim.addForce (ManyBody "charge" defaultManyBody { strength = if crowded then -45.0 else -260.0 }) s
  Sim.addForce (Collide "collide" defaultCollide { radius = if crowded then 6.0 else 22.0 }) s
  Sim.addForce (Center "centre" defaultCenter { x = width / 2.0, y = height / 2.0 }) s
  -- A node with no links feels only repulsion; a weak pull to the middle
  -- keeps it on the plate.
  Sim.addForce (PositionX "x" { x: width / 2.0, strength: 0.06 }) s
  Sim.addForce (PositionY "y" { y: height / 2.0, strength: 0.08 }) s
  Sim.onTick (tick slug { labelled: not crowded, looks } s) s
  Sim.start s

tick
  :: String
  -> { labelled :: Boolean, looks :: Array Mark }
  -> Sim.Simulation (key :: String, label :: String) (weight :: Number)
  -> Effect Unit
tick slug options s = do
  nodes <- Sim.getNodes s
  links <- Sim.getLinks s
  let
    at i = Array.index nodes i
    plain = Array.filter (\l -> l.source /= l.target) links
    loops = Array.filter (\l -> l.source == l.target) links
  _ <- rerender ("#" <> slug <> "-links") (linksTree at plain)
  _ <- rerender ("#" <> slug <> "-loops") (loopsTree at loops)
  _ <- rerender ("#" <> slug <> "-nodes") (nodesTree options.looks nodes)
  when options.labelled do
    void $ rerender ("#" <> slug <> "-labels") (labelsTree nodes)

linksTree :: forall r. (Int -> Maybe DefaultNode) -> Array { source :: Int, target :: Int, weight :: Number | r } -> Tree
linksTree at links =
  forEach "links" Line links (\l -> show l.source <> "-" <> show l.target) \link ->
    case at link.source, at link.target of
      Just from, Just to ->
        elem Line
          [ thunkedNum "x1" from.x
          , thunkedNum "y1" from.y
          , thunkedNum "x2" to.x
          , thunkedNum "y2" to.y
          , staticNum "stroke-width" (0.6 + 1.2 * sqrt link.weight)
          ] []
      _, _ -> elem Line [] []

-- | A self loop resolves to a link from a node to itself, which a line
-- | cannot show; draw it as a small ring on the node.
loopsTree :: forall r. (Int -> Maybe DefaultNode) -> Array { source :: Int | r } -> Tree
loopsTree at loops =
  forEach "loops" Circle loops (show <<< _.source) \loop ->
    case at loop.source of
      Just node ->
        elem Circle
          [ thunkedNum "cx" (node.x + 7.0)
          , thunkedNum "cy" (node.y - 7.0)
          , staticNum "r" 7.0
          ] []
      Nothing -> elem Circle [] []

-- | Keyed on the simulation index rather than the wire id: a duplicated
-- | id gives two nodes the same `key`, and both must be drawn.
nodesTree :: Array Mark -> Array DefaultNode -> Tree
nodesTree looks nodes =
  forEach "nodes" Circle nodes (show <<< _.id) \node ->
    let
      look = fromMaybe { fill: ink, stroke: plate } (Array.index looks node.id)
    in
      elem Circle
        [ thunkedNum "cx" node.x
        , thunkedNum "cy" node.y
        , staticNum "r" 6.5
        , staticStr "fill" look.fill
        , staticStr "stroke" look.stroke
        ]
        [ elem Title [ staticStr "textContent" node.key ] [] ]

labelsTree :: Array DefaultNode -> Tree
labelsTree nodes =
  forEach "labels" Text nodes (show <<< _.id) \node ->
    elem Text
      [ thunkedNum "x" node.x
      , thunkedNum "y" (node.y - 12.0)
      , staticStr "textContent" node.label
      ] []
