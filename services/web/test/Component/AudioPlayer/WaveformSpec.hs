-- | Render tests for the audio player of the dashboard.
module Component.AudioPlayer.WaveformSpec (spec) where

--------------------------------------------------------------------------------

import Component.AudioPlayer.Waveform qualified as WaveformPlayer
import Component.Button ((&))
import Component.Button qualified as Button
import Component.Card qualified as Card
import Data.Text.Lazy qualified as Lazy
import Lucid qualified
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Component.AudioPlayer.Waveform" $ do
  let html =
        Lucid.renderText $
          WaveformPlayer.render
            WaveformPlayer.Config
              { WaveformPlayer.playerId = "player-1",
                WaveformPlayer.audioUrl = "/media/audio/sample.mp3",
                WaveformPlayer.title = "Sample",
                WaveformPlayer.fileInputId = Nothing
              }

  it "is an inset card" $
    html `shouldSatisfy` Lazy.isPrefixOf (Lazy.dropEnd 2 (openingTag (Card.card Card.Inset [] mempty)))

  it "draws the play button with the shared primary button" $
    html `shouldSatisfy` Lazy.isInfixOf (classesOf (Button.render (Button.defaults & Button.primary) mempty))

  it "names the button in Title Case" $ do
    html `shouldSatisfy` Lazy.isInfixOf ">Play</button>"
    html `shouldSatisfy` Lazy.isInfixOf "isPlaying ? &#39;Pause&#39; : &#39;Play&#39;"

--------------------------------------------------------------------------------

-- | The opening tag of the first element.
openingTag :: Lucid.Html () -> Lazy.Text
openingTag el = Lazy.takeWhile (/= '>') (Lucid.renderText el) <> ">"

-- | The classes of the first element, with the start of the attribute.
classesOf :: Lucid.Html () -> Lazy.Text
classesOf el = "class=\"" <> Lazy.takeWhile (/= '"') (snd (Lazy.breakOnEnd "class=\"" (openingTag el)))
