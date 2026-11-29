-- | Code on the page is set by the ecosystem: signatures by Sigil, code
-- | blocks by Specimen. Both take their text from the generated snippets,
-- | which are extracted from compiled source.
module Zoo.Typeset
  ( signature
  , codeBlock
  , renderedType
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Sigil.Html (renderBody, renderSignature)
import Sigil.Parse (parseToRenderType)
import Sigil.Types (RenderType)
import Specimen.Block (extractBlocks)
import Specimen.Preprocess (glyphify)
import Specimen.Render (renderFragment)
import Zoo.Generated.Snippets (Snippet)

-- | A signature, set by Sigil. Sigil renders to an HTML string; it is placed
-- | as the element's content, the way Sigil's own `renderSignatureInto` does.
-- | A signature Sigil cannot parse is shown as plain text and marked.
signature :: forall w i. String -> String -> HH.HTML w i
signature name text = case parseToRenderType text of
  Just ast ->
    HH.div
      [ HP.class_ (HH.ClassName "sigil-signature")
      , HP.prop (HH.PropName "innerHTML") (renderSignature { name, ast, typeParams: [], className: Nothing })
      ]
      []
  Nothing ->
    HH.code [ HP.class_ (HH.ClassName "sigil-unparsed") ] [ HH.text (name <> " :: " <> text) ]

-- | A type on its own (no name), set by Sigil.
renderedType :: forall w i. RenderType -> HH.HTML w i
renderedType ast =
  HH.span
    [ HP.class_ (HH.ClassName "sigil-type")
    , HP.prop (HH.PropName "innerHTML") (renderBody { ast })
    ]
    []

-- | A block of code, set by Specimen from a compiled snippet.
codeBlock :: forall w i. String -> Snippet -> HH.HTML w i
codeBlock skin snippet =
  HH.div [ HP.classes [ HH.ClassName "specimen-doc", HH.ClassName skin ] ]
    [ renderFragment (extractBlocks (glyphify snippet.code)) ]
