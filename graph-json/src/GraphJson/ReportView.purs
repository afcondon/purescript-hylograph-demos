-- | The Diagnostics report, set as a definition list: the counts, then the
-- | problems (which fail a check), then the notes (which only inform).
module GraphJson.ReportView
  ( reportView
  ) where

import Prelude

import Data.Array as Array
import Data.String (joinWith)
import GraphJson.Reading (Reading(..))
import Hylograph.Graph.JSON (DecodeFailure(..), LinkJSON, printDecodeFailure, printDirection)
import Hylograph.Graph.JSON.Diagnostics (KeyCount, Report, hasProblems, printFieldHint)
import Hylograph.HATS (Attr, ElementType(..), Tree, elem, staticStr)
import Hylograph.HATS.Friendly as F

reportView :: Reading -> Tree
reportView = case _ of
  Unfetched problem -> refusal "Not fetched" problem
  Undecoded failure -> refusal (verdictOn failure) (printDecodeFailure failure)
  Decoded report -> accepted report

-- | Text that is not JSON at all is a different refusal from JSON that is
-- | not a graph.
verdictOn :: DecodeFailure -> String
verdictOn = case _ of
  NotJson _ -> "Not JSON"
  _ -> "Does not decode"

refusal :: String -> String -> Tree
refusal verdict problem =
  elem Div [ F.class_ "report" ]
    [ heading "fails" verdict
    , elem Pre [ F.class_ "error", text problem ] []
    ]

accepted :: Report -> Tree
accepted r =
  elem Div [ F.class_ "report" ]
    [ if hasProblems r then heading "fails" "Fails the check" else heading "passes" "Passes the check"
    , elem Dl []
        ( row "nodes" (show r.nodeCount)
            <> row "links" (show r.linkCount)
            <> row "directed" (printDirection r.directed)
        )
    , subhead "Problems"
    , elem Dl [ F.class_ "problems" ]
        ( listRow "duplicate node ids" r.duplicateIds
            <> listRow "dangling links" (map arrow r.dangling)
        )
    , subhead "Notes"
    , elem Dl []
        ( listRow "unrecognised top-level keys" r.absorbedGraphKeys
            <> listRow "unrecognised node keys" (map counted r.absorbedNodeKeys)
            <> listRow "unrecognised link keys" (map counted r.absorbedLinkKeys)
            <> listRow "isolated nodes" r.isolated
            <> listRow "self loops" (map arrow r.selfLoops)
            <> listRow "look-alike fields" (map printFieldHint r.fieldHints)
        )
    ]

heading :: String -> String -> Tree
heading tone words = elem Div [ F.class_ ("verdict " <> tone), text words ] []

subhead :: String -> Tree
subhead words = elem Div [ F.class_ "subhead", text words ] []

row :: String -> String -> Array Tree
row term value =
  [ elem Dt [ text term ] []
  , elem Dd [ text value ] []
  ]

-- | A list-valued row: "none" when empty, and at most `shown` items.
listRow :: String -> Array String -> Array Tree
listRow term = case _ of
  [] -> [ elem Dt [ text term ] [], elem Dd [ F.class_ "none", text "none" ] [] ]
  items ->
    [ elem Dt [ text term ] []
    , elem Dd [ F.class_ "flagged", text (abbreviate items) ] []
    ]
  where
  shown = 6
  abbreviate items =
    let
      rest = Array.length items - shown
    in
      joinWith ", " (Array.take shown items)
        <> if rest > 0 then " and " <> show rest <> " more" else ""

arrow :: LinkJSON -> String
arrow l = l.source <> " \x2192 " <> l.target

counted :: KeyCount -> String
counted k = k.key <> " (" <> show k.count <> ")"

text :: String -> Attr
text = staticStr "textContent"
