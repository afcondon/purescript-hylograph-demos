-- | The isometric demo: flare on the floor, turned a quarter at a time.
-- |
-- | A turn is the camera's azimuth moving 90° over a second, eased; every
-- | frame redraws the whole scene for the camera of that moment, into the
-- | same keyed elements, in that moment's painter's order.
module Isometric.Main (main) where

import Prelude

import Data.Either (Either(..))
import Data.Number (floor)
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Console as Console
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Hylograph.HATS (ElementType(..), Tree, elem, onClick, staticStr, withBehaviors)
import Hylograph.HATS.Friendly as F
import Hylograph.HATS.InterpreterTick (rerender)
import Hylograph.Isometric (Camera, Degrees(..), isometric, turnedBy)
import Hylograph.Transition.Easing (EasingType(..), toFunction)
import Hylograph.Transition.RAF (performanceNow, requestAnimationFrame)
import Isometric.Flare as Flare
import Isometric.Scene (Scene, build, picture, viewpointName)

type State = { azimuth :: Number, turning :: Boolean }

turnDuration :: Number
turnDuration = 1100.0

main :: Effect Unit
main = launchAff_ do
  loaded <- Flare.load "data/flare-2.json"
  liftEffect case loaded of
    Left problem -> Console.error problem
    Right flare -> start (build flare)

start :: Scene -> Effect Unit
start scene = do
  state <- Ref.new { azimuth: 45.0, turning: false }
  let
    draw azimuth = void $ rerender "#stage" (picture (cameraAt azimuth) scene)
    showControls = do
      now <- Ref.read state
      void $ rerender "#controls" (controls { turn: turn state draw showControls } now)
  draw 45.0
  showControls

cameraAt :: Number -> Camera
cameraAt azimuth = turnedBy (Degrees (azimuth - 45.0)) isometric

-- | Turn the camera a quarter, by `by` (+90 or -90), unless it is turning.
turn :: Ref State -> (Number -> Effect Unit) -> Effect Unit -> Number -> Effect Unit
turn state draw showControls by = do
  now <- Ref.read state
  unless now.turning do
    Ref.write now { turning = true } state
    showControls
    started <- performanceNow
    let
      ease = toFunction CubicInOut
      from = now.azimuth
      to = from + by
      frame stamp = do
        let progress = min 1.0 ((stamp - started) / turnDuration)
        draw (from + (to - from) * ease progress)
        if progress < 1.0 then void (requestAnimationFrame frame)
        else do
          Ref.write { azimuth: normalise to, turning: false } state
          draw (normalise to)
          showControls
    void (requestAnimationFrame frame)
  where
  normalise azimuth = azimuth - 360.0 * floor (azimuth / 360.0)

controls :: { turn :: Number -> Effect Unit } -> State -> Tree
controls act now =
  elem Div [ F.class_ "controls" ]
    [ withBehaviors [ onClick (act.turn (-90.0)) ] $
        elem Button [ F.class_ "button", F.attr "id" "turn-left", staticStr "textContent" "\x21BA Turn left" ] []
    , withBehaviors [ onClick (act.turn 90.0) ] $
        elem Button [ F.class_ "button", F.attr "id" "turn-right", staticStr "textContent" "Turn right \x21BB" ] []
    , elem Span
        [ F.class_ "viewpoint"
        , F.attr "id" "viewpoint"
        , F.attr "data-turning" (show now.turning)
        , staticStr "textContent"
            (if now.turning then "turning\x2026" else "seen from the " <> viewpointName (Degrees now.azimuth))
        ]
        []
    ]
