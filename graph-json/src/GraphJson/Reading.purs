-- | The five inputs, and what reading each one through
-- | hylograph-graph-json gives back.
module GraphJson.Reading
  ( Input
  , Reading(..)
  , inputs
  , fetchReading
  ) where

import Prelude

import Affjax.ResponseFormat as ResponseFormat
import Affjax.Web as AX
import Data.Either (Either(..))
import Effect.Aff (Aff)
import Hylograph.Graph.JSON (DecodeFailure)
import Hylograph.Graph.JSON.Diagnostics (Report, diagnose)

-- | One file the page reads, and what to say about it.
type Input =
  { slug :: String
  , file :: String
  , title :: String
  , about :: String
  }

-- | What came back. A file that decodes yields its report, which carries
-- | the decoded graph as `graph`; one that does not yields the library's
-- | reason, text that is not JSON among them (`NotJson`).
data Reading
  = Unfetched String
  | Undecoded DecodeFailure
  | Decoded Report

inputs :: Array Input
inputs =
  [ { slug: "canonical"
    , file: "canonical.json"
    , title: "Canonical"
    , about: "The library's reference file: nodes and links as arrays, string ids, weights at the top level of each link. Nothing to normalise."
    }
  , { slug: "wrapped"
    , file: "wrapped.json"
    , title: "Wrapped, with edges"
    , about: "The same graph in JSON Graph Format dress: a graph wrapper, nodes keyed by id, edges for links, per-item data under metadata. Each divergence is normalised away before decoding, so it draws and reports as the canonical file does."
    }
  , { slug: "miserables"
    , file: "miserables.json"
    , title: "Plain D3, with group"
    , about: "Les Misérables as D3's force examples ship it: a group on every node, a value on every link. The value is read as the link's weight, so line widths vary with how often two characters meet; the group is not a field of the format, so it is kept in attributes, named in the report, and used here for colour. The file says nothing about direction, and the report says so."
    }
  , { slug: "broken"
    , file: "broken.json"
    , title: "Broken on purpose"
    , about: "Decodes, but fails the check. A duplicated id: both parsers are drawn red, and links go to the later one, leaving the first alone. A link to a node never declared: listed, not drawn. A misspelled weight, kept as an unrecognised link key, and a weight nested inside attributes, named as a look-alike field: both links take the default weight. A self loop, drawn as a red ring, and a node nothing touches, drawn hollow."
    }
  , { slug: "unreadable"
    , file: "unreadable.json"
    , title: "Does not decode"
    , about: "Integer node ids. The format takes ids as strings only, so this document is refused whole, with a sentence naming the first bad id before the decoder's own detail."
    }
  ]

-- | Fetch a file and read its text through the library: one `diagnose`
-- | parses, decodes and reports.
fetchReading :: Input -> Aff Reading
fetchReading input = do
  response <- AX.get ResponseFormat.string ("data/" <> input.file)
  pure case response of
    Left problem -> Unfetched (AX.printError problem)
    Right { body } -> case diagnose body of
      Left failure -> Undecoded failure
      Right found -> Decoded found
