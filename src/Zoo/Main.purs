module Zoo.Main
  ( main
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Exception (throw)
import Halogen.Aff (awaitLoad, runHalogenAff, selectElement)
import Halogen.VDom.Driver (runUI)
import Specimen.Style (stylesheet)
import Web.DOM.Document (createElement)
import Web.DOM.Element as Element
import Web.DOM.Node (appendChild, firstChild, insertBefore, setTextContent)
import Web.DOM.ParentNode (QuerySelector(..))
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.HTMLElement as HTMLElement
import Web.HTML.Window (document)
import Zoo.App as App

main :: Effect Unit
main = runHalogenAff do
  awaitLoad
  installSpecimenStyle
  container <- selectElement (QuerySelector "#app")
  case container of
    Nothing -> liftEffect (throw "The page has no #app element")
    Just element -> void (runUI App.component unit element)

-- | Specimen's own stylesheet, from the package, as the first child of the
-- | page's head: ahead of Sigil's and the Zoo's stylesheets, so the Zoo's
-- | rules still override Specimen's as they did when Specimen's came first
-- | as a `<link>`. Rendering `Specimen.Style.styleElement` inside the app
-- | would put it in the body, after the Zoo's stylesheet, and reverse that.
installSpecimenStyle :: forall m. MonadEffect m => m Unit
installSpecimenStyle = liftEffect do
  htmlDocument <- document =<< window
  pageHead <- HTMLDocument.head htmlDocument
  case pageHead of
    Nothing -> throw "The page has no head element"
    Just headElement -> do
      style <- createElement "style" (HTMLDocument.toDocument htmlDocument)
      let styleNode = Element.toNode style
      let headNode = HTMLElement.toNode headElement
      setTextContent stylesheet styleNode
      firstNode <- firstChild headNode
      case firstNode of
        Nothing -> appendChild styleNode headNode
        Just existing -> insertBefore styleNode existing headNode
