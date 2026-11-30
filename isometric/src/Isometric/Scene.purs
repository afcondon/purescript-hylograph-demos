-- | Flare lying on the floor: a radial tidy tree (hylograph-layout's), each
-- | node a disc sized by its value, a spike on each disc for its share of
-- | its parent's value, all seen through hylograph-isometric's camera.
-- |
-- | The scene is built once, in floor coordinates; `picture` draws it for a
-- | camera. Every mark, face and link is keyed, so drawing it again for a
-- | turned camera moves what is already on the page.
module Isometric.Scene
  ( Scene
  , Mark
  , Link
  , build
  , picture
  , viewpointName
  ) where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.Number (cos, pi, sin, sqrt)
import Data.Number.Format (fixed, toStringWith)
import Data.Tuple (Tuple(..))
import DataViz.Layout.Hierarchy.Placed as Placed
import DataViz.Layout.Hierarchy.Tree (defaultTreeConfig)
import Hylograph.HATS (ElementType(Group, Path, SVG, Text, Title), Tree, elem, forEach, staticStr, thunkedStr)
import Hylograph.HATS.Friendly as F
import Hylograph.Isometric (Camera, Degrees(..), Facing(..), Outline(..), Point, Spike(..), SpikeShape(..), azimuthOf, circlePoints, cylinder, project, shadowOutline, spikeOutline)
import Hylograph.Isometric.HATS (inPaintersOrder, pathData, prismFaces)
import Isometric.Flare (Flare(..))

-- | A node, put on the floor.
type Mark =
  { key :: String
  , name :: String
  , depth :: Int
  , leaf :: Boolean
  , centre :: Point
  , radius :: Number
  , value :: Number
  , share :: Maybe Number -- of its parent's value; the root has no parent
  }

type Link = { key :: String, from :: Point, to :: Point }

type Scene = { marks :: Array Mark, links :: Array Link, floorRadius :: Number }

-- | Floor units. The tree's leaves are at most this far from the root.
floorRadius :: Number
floorRadius = 420.0

discHeight :: Number
discHeight = 3.0

-- | The tallest spike: a node that is all of its parent.
spikeReach :: Number
spikeReach = 150.0

build :: Flare -> Scene
build flare =
  let
    placed = Placed.tree (defaultTreeConfig { size = { width: 1.0, height: floorRadius } })
      { root: flare
      , children: \(Flare node) -> node.children
      , value: \(Flare node) -> node.size
      , key: \(Flare node) -> node.path
      }
    rootValue = maybe 1.0 _.value (Map.lookup (pathOf flare) placed)
    onFloor placement =
      let
        angle = 2.0 * pi * 0.985 * placement.x - pi / 2.0
      in
        { x: placement.y * cos angle, y: placement.y * sin angle }
    nodes = walk Nothing flare
    markOf { node: Flare node, parent } = do
      placement <- Map.lookup node.path placed
      let
        parentValue = parent >>= \path -> _.value <$> Map.lookup path placed
      pure
        { key: node.path
        , name: node.name
        , depth: placement.depth
        , leaf: placement.leaf
        , centre: onFloor placement
        , radius: 1.6 + 14.0 * sqrt (placement.value / rootValue)
        , value: placement.value
        , share: parentValue <#> \total -> if total > 0.0 then placement.value / total else 0.0
        }
    marks = Array.mapMaybe markOf nodes
    centres = Map.fromFoldable (marks <#> \mark -> Tuple mark.key mark.centre)
    links = nodes # Array.mapMaybe \{ node: Flare node, parent } -> do
      from <- parent >>= \path -> Map.lookup path centres
      to <- Map.lookup node.path centres
      pure { key: node.path, from, to }
  in
    { marks, links, floorRadius }
  where
  pathOf (Flare node) = node.path
  walk parent node@(Flare inner) =
    [ { node, parent } ] <> Array.concatMap (walk (Just inner.path)) inner.children

-- ---------------------------------------------------------------------------
-- Drawing

-- | Which isometric viewpoint an azimuth is (to the nearest quarter).
viewpointName :: Degrees -> String
viewpointName (Degrees azimuth) =
  let
    quarter = Int.round ((azimuth - 45.0) / 90.0)
    turned = ((quarter `mod` 4) + 4) `mod` 4
  in
    case turned of
      0 -> "south-east"
      1 -> "south-west"
      2 -> "north-west"
      _ -> "north-east"

picture :: Camera -> Scene -> Tree
picture camera scene =
  elem SVG
    [ F.viewBox (-450.0) (-370.0) 900.0 640.0
    , F.class_ "floor-scene"
    , F.attr "data-azimuth" (let Degrees a = azimuthOf camera in toStringWith (fixed 2) a)
    , F.preserveAspectRatio "xMidYMid meet"
    ]
    [ elem Group [ F.class_ "rings" ]
        [ forEach "rings" Path rings show \depth ->
            elem Path
              [ thunkedStr "d" (pathData (ring (scene.floorRadius * Int.toNumber depth / 4.0)))
              , F.class_ (if depth == 4 then "ring edge" else "ring")
              ]
              []
        ]
    , elem Group [ F.class_ "links" ]
        [ forEach "links" Path scene.links _.key \link ->
            elem Path [ thunkedStr "d" (linePath link) ] []
        ]
    , elem Group [ F.class_ "marks" ]
        [ inPaintersOrder "marks" Group camera
            { footprint: \mark -> Circle { centre: mark.centre, radius: mark.radius }
            , key: _.key
            , template: markTree
            }
            scene.marks
        ]
    , elem Group [ F.class_ "labels" ]
        [ forEach "labels" Text labelled _.key \mark ->
            let at = project camera { x: mark.centre.x, y: mark.centre.y, z: discHeight + spikeHeight mark + 6.0 }
            in elem Text [ thunkedStr "x" (show at.x), thunkedStr "y" (show at.y), staticStr "textContent" mark.name ] []
        ]
    ]
  where
  rings = [ 1, 2, 3, 4 ]
  ring radius = map (\p -> project camera { x: p.x, y: p.y, z: 0.0 })
    (circlePoints { centre: { x: 0.0, y: 0.0 }, radius } { from: 0.0, sweep: 2.0 * pi * 95.0 / 96.0, count: 96 })
  linePath link =
    let
      from = project camera { x: link.from.x, y: link.from.y, z: 0.0 }
      to = project camera { x: link.to.x, y: link.to.y, z: 0.0 }
    in
      "M" <> show from.x <> "," <> show from.y <> "L" <> show to.x <> "," <> show to.y
  -- the top-level packages big enough for their names not to collide
  labelled = Array.filter (\mark -> mark.depth == 1 && maybe false (_ >= 0.05) mark.share) scene.marks

  markTree mark =
    let
      disc = cylinder { centre: mark.centre, radius: mark.radius } { base: 0.0, height: discHeight }
      spike = Spike
        { foot: { x: mark.centre.x, y: mark.centre.y, z: discHeight }
        , height: spikeHeight mark
        , width: 3.0
        , shape: Needle
        }
      ink = if mark.leaf then leafInk else branchInk
    in
      elem Group [ F.class_ "mark" ]
        ( [ elem Title [ staticStr "textContent" (describe mark) ] []
          , prismFaces "disc" (\face -> [ thunkedStr "fill" (ink face.facing), F.class_ "disc" ]) camera disc
          ]
            <> case mark.share of
              Nothing -> []
              Just share ->
                [ elem Path [ thunkedStr "d" (pathData (shadowOutline camera spike)), F.class_ "shadow" ] []
                , elem Path
                    [ thunkedStr "d" (pathData (spikeOutline camera spike))
                    , F.class_ "spike"
                    , staticStr "fill" (spikeColour share)
                    ]
                    []
                ]
        )

spikeHeight :: Mark -> Number
spikeHeight mark = case mark.share of
  Nothing -> 0.0
  Just share -> spikeReach * share

leafInk :: Facing -> String
leafInk = case _ of
  Upward -> "#F3F1EC"
  Around -> "#C9C4B8"
  Leftward -> "#DDD9D0"
  Rightward -> "#C9C4B8"
  Downward -> "#B5B0A4"

branchInk :: Facing -> String
branchInk = case _ of
  Upward -> "#3C4247"
  Around -> "#1B1F22"
  Leftward -> "#2B3034"
  Rightward -> "#1B1F22"
  Downward -> "#111416"

-- | From a pale to a deep red as a node's share of its parent grows.
spikeColour :: Number -> String
spikeColour share =
  let
    lightness = 78.0 - 40.0 * sqrt (max 0.0 (min 1.0 share))
  in
    "hsl(6, 72%, " <> toStringWith (fixed 1) lightness <> "%)"

describe :: Mark -> String
describe mark =
  mark.key <> " \x2014 " <> show (Int.round mark.value) <> case mark.share of
    Nothing -> ""
    Just share -> ", " <> toStringWith (fixed 1) (100.0 * share) <> "% of its parent"

