-- | Flow Page
-- |
-- | Shows Sankey/ribbon flow diagrams: acyclic and end-cyclic.
-- | Full-width, full-color diagrams with HATS coordinated highlighting.
-- | Under each Sankey, the same rows as an abacus diagram: quantity by
-- | counted units, at a worth the reader chooses.
module Gallery.FlowPage where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number.Format (toString)
import Effect (Effect)
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (liftEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP

import DataViz.Layout.Abacus (Tally(..), UnitWorth, niceWorthFor, worthOf)
import DataViz.Layout.Sankey.Types (LinkCSVRow)
import Gallery.FlowData (SankeyData, loadSankeyData)
import Gallery.RenderHATS as HATS

-- =============================================================================
-- Datasets
-- =============================================================================

-- | End cycle: circular economy (output feeds back to input)
endCycleData :: Array LinkCSVRow
endCycleData =
  [ { s: "Raw Material", t: "Manufacturing", v: 50.0 }
  , { s: "Manufacturing", t: "Distribution", v: 45.0 }
  , { s: "Manufacturing", t: "Scrap", v: 5.0 }
  , { s: "Distribution", t: "Consumer", v: 40.0 }
  , { s: "Distribution", t: "Waste", v: 5.0 }
  , { s: "Consumer", t: "Disposal", v: 15.0 }
  , { s: "Consumer", t: "Collection", v: 25.0 }
  , { s: "Collection", t: "Recycling", v: 20.0 }
  , { s: "Collection", t: "Waste", v: 5.0 }
  , { s: "Recycling", t: "Raw Material", v: 18.0 }
  , { s: "Scrap", t: "Recycling", v: 4.0 }
  ]

-- =============================================================================
-- The abacus: what a unit is worth
-- =============================================================================

-- | The two flows on this page that are drawn both ways.
data Picture
  = EnergyPicture
  | LoopPicture

derive instance eqPicture :: Eq Picture

-- | The worths on offer for a flow, coarsest first: the nice worths (1, 2
-- | or 5 times a power of ten) at which its largest node has at most 20,
-- | 60, 150 and 400 units.
worthSteps :: Array LinkCSVRow -> Array UnitWorth
worthSteps rows = Array.nub (map (\most -> niceWorthFor most (HATS.abacusLinks rows)) [ 20, 60, 150, 400 ])

-- | The step a picture opens at: the second, the largest node at most 60
-- | units.
openingStep :: Int
openingStep = 1

-- | The worth at a step, and whether its units are set in fives: they are
-- | once the worth is finer than the one the picture opens at, when there
-- | are many to count.
choiceAt :: Int -> Array LinkCSVRow -> Maybe { worth :: UnitWorth, tally :: Tally }
choiceAt step rows = Array.index (worthSteps rows) step <#> \worth ->
  { worth, tally: if step > openingStep then TalliedBy { every: 5, gap: 3.0 } else Untallied }

-- =============================================================================
-- Types
-- =============================================================================

type State =
  { sankeyData :: Maybe SankeyData
  , loading :: Boolean
  , error :: Maybe String
  , energyStep :: Int
  , loopStep :: Int
  }

data Action
  = Initialize
  | SankeyLoaded (Either String SankeyData)
  | RenderLayouts
  | SetWorthStep Picture Int

-- =============================================================================
-- Component
-- =============================================================================

component :: forall query input output m. MonadAff m => H.Component query input output m
component = H.mkComponent
  { initialState
  , render
  , eval: H.mkEval $ H.defaultEval
      { handleAction = handleAction
      , initialize = Just Initialize
      }
  }

initialState :: forall input. input -> State
initialState _ =
  { sankeyData: Nothing
  , loading: true
  , error: Nothing
  , energyStep: openingStep
  , loopStep: openingStep
  }

-- =============================================================================
-- Render
-- =============================================================================

render :: forall m. State -> H.ComponentHTML Action () m
render state =
  HH.div
    [ HP.class_ (H.ClassName "gallery-container") ]
    [ renderHeader
    , HH.div
        [ HP.class_ (H.ClassName "ribbon-grid") ]
        [ renderAcyclicCard
        , renderAbacusCard
            { title: "Abacus Diagram"
            , badge: "Acyclic"
            , description:
                [ "The same energy flows, counted instead of measured: each node is a grid of equal units, ten to a line, and a round unit has the colour of the node its energy came from (the colour of its ribbon above). Square units, in a node's own colour, arose there: all of a source, and whatever a node sends out beyond what it received. Hover a node to see where what it sends ends up."
                , "What the Sankey still does better: that what goes in comes out, seen at a glance in the widths, and how much went along each path. A wire here says only that two nodes are joined; one that passes over a column runs in a lane between the nodes there."
                ]
            , measure: "TWh"
            , viewportId: "flow-acyclic-abacus"
            , picture: EnergyPicture
            , step: state.energyStep
            , rows: map _.links state.sankeyData
            }
        , renderEndCyclicCard
        , renderAbacusCard
            { title: "Looping Abacus"
            , badge: "EndCyclic"
            , description:
                [ "The same circular economy, counted. The link that closes the cycle is the dashed wire that turns back underneath everything; nothing is drawn twice. Round units were carried in, in the colour of the node they came from; square units, in a node's own colour, arose there: Raw Material receives 18 recycled and sends out 50, so 32 arise in it."
                ]
            , measure: "of material"
            , viewportId: "flow-end-cyclic-abacus"
            , picture: LoopPicture
            , step: state.loopStep
            , rows: Just endCycleData
            }
        , renderGeneralizedNote
        ]
    , renderFooter
    ]

renderHeader :: forall m. H.ComponentHTML Action () m
renderHeader =
  HH.div
    [ HP.class_ (H.ClassName "gallery-header") ]
    [ HH.h1_ [ HH.text "Flow Layouts" ]
    , HH.p
        [ HP.class_ (H.ClassName "subtitle") ]
        [ HH.text "Sankey and ribbon diagrams \x2014 acyclic and cyclic flow" ]
    , HH.p
        [ HP.class_ (H.ClassName "gallery-nav") ]
        [ HH.a [ HP.href "#" ] [ HH.text "\x2190 Gallery" ]
        , HH.text " \x00b7 "
        , HH.a [ HP.href "#relational" ] [ HH.text "Relational" ]
        , HH.text " \x00b7 "
        , HH.a [ HP.href "#hierarchy" ] [ HH.text "Hierarchy" ]
        , HH.text " \x00b7 "
        , HH.a [ HP.href "#pattern" ] [ HH.text "Pattern" ]
        ]
    ]

renderAcyclicCard :: forall m. H.ComponentHTML Action () m
renderAcyclicCard =
  HH.div
    [ HP.class_ (H.ClassName "ribbon-card") ]
    [ HH.div
        [ HP.class_ (H.ClassName "ribbon-card-header") ]
        [ HH.h3_ [ HH.text "Sankey Diagram" ]
        , HH.span
            [ HP.class_ (H.ClassName "ribbon-topology-badge topology-Acyclic") ]
            [ HH.text "Acyclic" ]
        ]
    , HH.p
        [ HP.class_ (H.ClassName "ribbon-card-description") ]
        [ HH.text "Energy flows from source to consumption. Conservation of flow at each node." ]
    , HH.div
        [ HP.class_ (H.ClassName "ribbon-viewport")
        , HP.id "flow-acyclic"
        ]
        []
    ]

renderEndCyclicCard :: forall m. H.ComponentHTML Action () m
renderEndCyclicCard =
  HH.div
    [ HP.class_ (H.ClassName "ribbon-card") ]
    [ HH.div
        [ HP.class_ (H.ClassName "ribbon-card-header") ]
        [ HH.h3_ [ HH.text "Looping Sankey" ]
        , HH.span
            [ HP.class_ (H.ClassName "ribbon-topology-badge topology-EndCyclic") ]
            [ HH.text "EndCyclic" ]
        ]
    , HH.p
        [ HP.class_ (H.ClassName "ribbon-card-description") ]
        [ HH.text "Circular economy \x2014 recycled material flows back to raw input. Faded copies show the repeating cycle." ]
    , HH.div
        [ HP.class_ (H.ClassName "ribbon-viewport")
        , HP.id "flow-end-cyclic"
        ]
        []
    ]

type AbacusCard =
  { title :: String
  , badge :: String
  , description :: Array String
  , measure :: String
  , viewportId :: String
  , picture :: Picture
  , step :: Int
  , rows :: Maybe (Array LinkCSVRow)
  }

-- | An abacus under its Sankey: what it is, what one unit is worth (said in
-- | a line, since nothing else in the picture can say it), and a choice of
-- | worths.
renderAbacusCard :: forall m. AbacusCard -> H.ComponentHTML Action () m
renderAbacusCard card =
  HH.div
    [ HP.class_ (H.ClassName "ribbon-card") ]
    ( [ HH.div
          [ HP.class_ (H.ClassName "ribbon-card-header") ]
          [ HH.h3_ [ HH.text card.title ]
          , HH.span
              [ HP.class_ (H.ClassName ("ribbon-topology-badge topology-" <> card.badge)) ]
              [ HH.text card.badge ]
          ]
      ]
        <> map (\words -> HH.p [ HP.class_ (H.ClassName "ribbon-card-description") ] [ HH.text words ]) card.description
        <>
          [ HH.p
              [ HP.class_ (H.ClassName "abacus-worth") ]
              [ HH.text (worthLine card) ]
          , HH.div
              [ HP.class_ (H.ClassName "masonry-controls abacus-controls") ]
              ( [ HH.span [ HP.class_ (H.ClassName "masonry-label") ] [ HH.text "One unit is:" ] ]
                  <> Array.mapWithIndex (worthButton card) (fromMaybe [] (map worthSteps card.rows))
              )
          , HH.div
              [ HP.class_ (H.ClassName "ribbon-viewport abacus-viewport")
              , HP.id card.viewportId
              ]
              []
          ]
    )

-- | What one unit is worth, in words.
worthLine :: AbacusCard -> String
worthLine card = case card.rows >>= choiceAt card.step of
  Nothing -> ""
  Just choice ->
    "One unit is " <> toString (worthOf choice.worth) <> " " <> card.measure
      <> ". A small unit is an amount less than one unit; an open unit is none."
      <> case choice.tally of
        Untallied -> ""
        TalliedBy _ -> " Units are set in fives, across and down, to keep them countable."

worthButton :: forall m. AbacusCard -> Int -> UnitWorth -> H.ComponentHTML Action () m
worthButton card step worth =
  HH.button
    [ HP.classes
        ( [ H.ClassName "masonry-btn" ]
            <> if step == card.step then [ H.ClassName "active" ] else []
        )
    , HE.onClick \_ -> SetWorthStep card.picture step
    ]
    [ HH.text (toString (worthOf worth) <> " " <> card.measure) ]

-- | Note about the generalized flow diagram capability
renderGeneralizedNote :: forall m. H.ComponentHTML Action () m
renderGeneralizedNote =
  HH.div
    [ HP.class_ (H.ClassName "ribbon-note") ]
    [ HH.p_
        [ HH.text "The layout engine behind these diagrams is generalized beyond Sankey. The node sizing function is a parameter \x2014 any fold over incident flows \x2014 not hardcoded to conservation-of-flow. We're looking for a compelling real-world dataset that naturally calls for different flow semantics. "
        , HH.a
            [ HP.href "https://github.com/afcondon/purescript-hylograph-layout/issues" ]
            [ HH.text "Get in touch" ]
        , HH.text " if you have one."
        ]
    ]

renderFooter :: forall m. H.ComponentHTML Action () m
renderFooter =
  HH.div
    [ HP.class_ (H.ClassName "gallery-footer") ]
    [ HH.p_
        [ HH.text "From the "
        , HH.a
            [ HP.href "https://github.com/afcondon/purescript-d3-layout" ]
            [ HH.text "hylograph-layout" ]
        , HH.text " library"
        ]
    ]

-- =============================================================================
-- Actions
-- =============================================================================

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action () output m Unit
handleAction = case _ of
  Initialize -> do
    sankeyResult <- liftAff loadSankeyData
    handleAction (SankeyLoaded sankeyResult)

  SankeyLoaded result -> do
    case result of
      Left _ -> pure unit
      Right sankeyData -> do
        H.modify_ _ { sankeyData = Just sankeyData, loading = false }
        handleAction RenderLayouts

  RenderLayouts -> do
    state <- H.get
    liftEffect $ renderFlowLayouts state

  -- only the abacus whose worth changed is drawn again
  SetWorthStep picture step -> do
    case picture of
      EnergyPicture -> H.modify_ _ { energyStep = step }
      LoopPicture -> H.modify_ _ { loopStep = step }
    state <- H.get
    liftEffect $ renderAbacus picture state

renderFlowLayouts :: State -> Effect Unit
renderFlowLayouts state = do
  case state.sankeyData of
    Nothing -> pure unit
    Just sankeyData ->
      HATS.renderSankeyWide "#flow-acyclic" sankeyData.links 900.0 350.0

  HATS.renderSankeyWide "#flow-end-cyclic" endCycleData 900.0 350.0

  renderAbacus EnergyPicture state
  renderAbacus LoopPicture state

renderAbacus :: Picture -> State -> Effect Unit
renderAbacus picture state = case picture of
  EnergyPicture -> draw "#flow-acyclic-abacus" state.energyStep (map _.links state.sankeyData)
  LoopPicture -> draw "#flow-end-cyclic-abacus" state.loopStep (Just endCycleData)
  where
  draw selector step rows = case rows >>= \known -> choiceAt step known <#> \choice -> HATS.renderAbacus selector choice known of
    Just drawn -> drawn
    Nothing -> pure unit
