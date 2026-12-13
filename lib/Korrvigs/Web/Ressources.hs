module Korrvigs.Web.Ressources where

import Control.Arrow
import qualified Data.Map as M
import Data.Text (Text)
import Korrvigs.Utils.Base16
import Korrvigs.Web.Ressources.Helpers
import Text.Blaze.Html
import Text.Cassius
import Yesod
import Yesod.Static

data CssFile
  = CssDefault
  | CssFont
  | CssHeader
  | CssForms
  | CssEntry
  | CssSidenote
  | CssSyndicates
  | CssLog
  | CssContact
  deriving (Eq, Show, Read, Bounded, Enum)

cssName :: CssFile -> Text
cssName CssDefault = "default.css"
cssName CssFont = "fonts.css"
cssName CssHeader = "header.css"
cssName CssForms = "forms.css"
cssName CssEntry = "entry.css"
cssName CssSidenote = "sidenote.css"
cssName CssSyndicates = "syndicates.css"
cssName CssLog = "log.css"
cssName CssContact = "contact.css"

instance PathPiece CssFile where
  toPathPiece = cssName
  fromPathPiece = flip M.lookup (M.fromList $ (cssName &&& id) <$> [minBound .. maxBound])

type CssRender site = CssUrl (Route site)

resolveCSS :: (Base16Index -> Text) -> (Route Static -> Route site) -> CssFile -> CssRender site
resolveCSS base _ CssDefault = $(cassiusFile $ css "default.cassius")
resolveCSS _ mkStatic CssFont = charisFontFamily mkStatic
resolveCSS _ _ CssHeader = $(cassiusFile $ css "header.cassius")
resolveCSS _ _ CssForms = $(cassiusFile $ css "forms.cassius")
resolveCSS _ _ CssEntry = $(cassiusFile $ css "entry.cassius")
resolveCSS _ _ CssSidenote = $(cassiusFile $ css "sidenote.cassius")
resolveCSS _ _ CssSyndicates = $(cassiusFile $ css "syndicates.cassius")
resolveCSS _ _ CssLog = $(cassiusFile $ css "log.cassius")
resolveCSS _ _ CssContact = $(cassiusFile $ css "contact.cassius")

korrvigsJS :: (Route Static -> Route site) -> Text -> WidgetFor site ()
korrvigsJS mkStatic jsFile =
  addScript $ mkStatic $ StaticRoute ["korrvigs", jsFile] []

charisFontFamily :: (Route Static -> Route site) -> CssRender site
charisFontFamily mkStatic =
  [cassius|
    @font-face
      font-family: CharisSILW
      src: url(@{fontRoute "CharisSIL-Regular.woff2"})
    @font-face
      font-family: CharisSILW
      font-style: italic
      src: url(@{fontRoute "CharisSIL-Italic.woff2"})
    @font-face
      font-family: CharisSILW
      font-weight: bold
      src: url(@{fontRoute "CharisSIL-Bold.woff2"})
    @font-face
      font-family: CharisSILW
      font-weight: bold
      font-style: italic
      src: url(@{fontRoute "CharisSIL-BoldItalic.woff2"})
  |]
  where
    fontRoute name = mkStatic $ StaticRoute ["font", name] []

defaultCss :: (CssFile -> Route site) -> WidgetFor site ()
defaultCss mkCss = do
  addStylesheetRemote "https://cdn.jsdelivr.net/npm/firacode@6.2.0/distr/fira_code.css"
  addStylesheet $ mkCss CssDefault
  addStylesheet $ mkCss CssFont

header :: (Route Static -> Route site) -> (CssFile -> Route site) -> [(Bool, Text, Route site)] -> WidgetFor site ()
header mkStatic mkCss pages = do
  toWidget $(whamletFile $ html "header.hamlet")
  addStylesheet $ mkCss CssHeader
  korrvigsJS mkStatic "header.js"

formsStyle :: (CssFile -> Route site) -> WidgetFor site ()
formsStyle mkCss = addStylesheet $ mkCss CssForms

entryStyle :: (CssFile -> Route site) -> WidgetFor site ()
entryStyle mkCss = do
  addStylesheet $ mkCss CssEntry
  addStylesheet $ mkCss CssSidenote

logStyle :: (CssFile -> Route site) -> WidgetFor site ()
logStyle mkCss = addStylesheet $ mkCss CssLog

contactStyle :: (CssFile -> Route site) -> WidgetFor site ()
contactStyle mkCss = addStylesheet $ mkCss CssContact

leaflet :: (Route Static -> Route site) -> WidgetFor site ()
leaflet mkStatic = do
  addScript $ mkStatic $ StaticRoute ["leaflet", "leaflet.js"] []
  addStylesheet $ mkStatic $ StaticRoute ["leaflet", "leaflet.css"] []

visNetwork :: (Route Static -> Route site) -> WidgetFor site ()
visNetwork mkStatic =
  addScript $ mkStatic $ StaticRoute ["vis", "vis-network.min.js"] []

visTimeline :: (Route Static -> Route site) -> WidgetFor site ()
visTimeline mkStatic =
  addScript $ mkStatic $ StaticRoute ["vis", "vis-timeline-graph2d.min.js"] []

mathjax :: (Route Static -> Route site) -> WidgetFor site ()
mathjax mkStatic = do
  toWidgetHead $
    preEscapedToHtml
      ( "\
        \<script type=\"text/x-mathjax-config\">\
        \  MathJax: {\
        \    tex: {\
        \      inlineMath: [['\\\\(', '\\\\)']],\
        \      processEscapes: true\
        \    }\
        \  }\
        \</script>" ::
          Text
      )
  addScriptAttrs (mkStatic $ StaticRoute ["mathjax", "es5", "tex-mml-chtml.js"] []) [("id", "Mathjax-Script"), ("async", "")]

photoswipe :: (Route Static -> Route site) -> WidgetFor site ()
photoswipe mkStatic =
  addStylesheet $ mkStatic $ StaticRoute ["photoswipe", "photoswipe.css"] []

mtdtCode :: (Route Static -> Route site) -> WidgetFor site ()
mtdtCode mkStatic = korrvigsJS mkStatic "mtdt.js"

actionsCode :: (Route Static -> Route site) -> WidgetFor site ()
actionsCode mkStatic = korrvigsJS mkStatic "actions.js"

checkboxCode :: (Route Static -> Route site) -> WidgetFor site ()
checkboxCode mkStatic = do
  popperJS mkStatic
  korrvigsJS mkStatic "checkbox.js"

codeMenuCode :: (Route Static -> Route site) -> WidgetFor site ()
codeMenuCode mkStatic = korrvigsJS mkStatic "code-menu.js"

headerMenuCode :: (Route Static -> Route site) -> WidgetFor site ()
headerMenuCode mkStatic = korrvigsJS mkStatic "header-menu.js"

ace :: (Route Static -> Route site) -> WidgetFor site ()
ace mkStatic =
  addScript $ mkStatic $ StaticRoute ["ace", "ace.js"] []

fuse :: (Route Static -> Route site) -> WidgetFor site ()
fuse mkStatic =
  addScript $ mkStatic $ StaticRoute ["fuse", "fuse.js"] []

fullcalendar :: (Route Static -> Route site) -> WidgetFor site ()
fullcalendar mkStatic =
  addScript $ mkStatic $ StaticRoute ["fullcalendar", "index.global.min.js"] []

epubJs :: (Route Static -> Route site) -> WidgetFor site ()
epubJs mkStatic = do
  addScript $ mkStatic $ StaticRoute ["jszip", "jszip.min.js"] []
  addScript $ mkStatic $ StaticRoute ["epub", "epub.min.js"] []

popperJS :: (Route Static -> Route site) -> WidgetFor site ()
popperJS mkStatic =
  addScript $ mkStatic $ StaticRoute ["popperjs", "popperjs.min.js"] []

itemCode :: (Route Static -> Route site) -> WidgetFor site ()
itemCode mkStatic = korrvigsJS mkStatic "item.js"

synCode :: (Route Static -> Route site) -> WidgetFor site ()
synCode mkStatic = korrvigsJS mkStatic "syn-menu.js"

andypfJsonViewer :: (Route Static -> Route site) -> WidgetFor site ()
andypfJsonViewer mkStatic =
  addScript $ mkStatic $ StaticRoute ["andypf", "json-viewer.js"] []

foliateJS :: (Route Static -> Route site) -> WidgetFor site ()
foliateJS mkStatic =
  addScriptAttrs (mkStatic $ StaticRoute ["foliate", "main.js"] []) [("type", "module")]

threePipeJS :: (Route Static -> Route site) -> WidgetFor site ()
threePipeJS mkStatic = do
  addScript $ mkStatic $ StaticRoute ["threepipe", "threepipe.js"] []
  addScriptAttrs
    (mkStatic $ StaticRoute ["threepipe", "main.js"] [])
    [("type", "module")]

syndicates :: (Route Static -> Route site) -> (CssFile -> Route site) -> WidgetFor site ()
syndicates mkStatic mkCss = do
  addStylesheet $ mkCss CssSyndicates
  korrvigsJS mkStatic "syndicates.js"
