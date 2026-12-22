-- | The graph-json demo: five files read through hylograph-graph-json,
-- | each drawn beside the library's Diagnostics report on it.
-- |
-- | The library does the reading and the checking (`Diagnostics.diagnose`,
-- | whose report carries the decoded graph) and the adapting (`toSimIn`);
-- | this module only lays the panels out and starts a simulation for
-- | each graph that decoded.
module GraphJson.Main (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import GraphJson.Drawing as Drawing
import GraphJson.Reading (Input, Reading(..), fetchReading, inputs)
import GraphJson.ReportView (reportView)
import Hylograph.HATS (ElementType(..), Tree, elem, forEach, staticStr)
import Hylograph.HATS.Friendly as F
import Hylograph.HATS.InterpreterTick (rerender)

type Panel = { input :: Input, reading :: Reading }

main :: Effect Unit
main = launchAff_ do
  readings <- traverse fetchReading inputs
  let panels = Array.zipWith { input: _, reading: _ } inputs readings
  liftEffect do
    _ <- rerender "#panels" (panelsTree panels)
    for_ panels \panel -> case panel.reading of
      Decoded report -> Drawing.draw panel.input.slug report
      _ -> pure unit

panelsTree :: Array Panel -> Tree
panelsTree panels =
  elem Div [ F.class_ "panels" ]
    [ forEach "panels" Section panels _.input.slug panelTree ]

panelTree :: Panel -> Tree
panelTree { input, reading } =
  elem Section [ F.class_ "panel", F.attr "id" input.slug ]
    [ elem Div [ F.class_ "caption" ]
        [ elem Div [ F.class_ "title", text input.title ] []
        , elem Anchor [ F.class_ "file", F.attr "href" ("data/" <> input.file), text input.file ] []
        , elem P [ F.class_ "about", text input.about ] []
        ]
    , elem Div [ F.class_ "figure" ]
        [ case reading of
            Decoded _ -> Drawing.stage input.slug
            _ -> elem Div [ F.class_ "nothing", text "Nothing to draw." ] []
        , reportView reading
        ]
    ]
  where
  text = staticStr "textContent"
