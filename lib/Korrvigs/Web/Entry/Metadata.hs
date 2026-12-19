module Korrvigs.Web.Entry.Metadata where

import Control.Lens
import qualified Data.CaseInsensitive as CI
import Data.Text (Text)
import Korrvigs.Entry
import Korrvigs.Monad
import Korrvigs.Web.Backend
import qualified Korrvigs.Web.Ressources as Rcs
import Korrvigs.Web.Routes
import qualified Korrvigs.Web.Widgets as Wdgs
import Opaleye
import Yesod

widget :: Entry -> Handler Widget
widget entry = do
  mtdt <- rSelect $ do
    mtdt <- selectTable entriesMetadataTable
    where_ $ mtdt ^. sqlEntry .== sqlInt4 (entry ^. entryId)
    pure $ mtdt ^. sqlKey
  mtdts <- mapM (\key -> (key,) <$> newIdent) mtdt
  pure $ do
    Rcs.mtdtCode StaticR
    [whamlet|
  <details .common-details>
    <summary>Metadata
    <table .metadata-table korr-url=@{EntryMtdtR (WId i)}>
      <tr>
        <th>Key
        <th>Value
      $forall (key,ident) <- mtdts
        <tr ##{ident}>
          <td .mtdt-key>#{CI.foldedCase key}
          <td .mtdt-value data-mtdt-value-for=#{CI.foldedCase key} data-mtdt-for=#{unId i}>
            ^{mtdtValWidget key}
          <td .mtdt-button-case>
            <button .mtdt-button .mtdt-edit-button data-mtdt-id=#{ident}>✎
          <td .mtdt-button-case>
            <button .mtdt-button .mtdt-rm-button data-mtdt-id=#{ident}>❌
      <tr>
        <td colspan=2>
          <button .mtdt-button #mtdt-add-button>➕
  |]
  where
    i = entry ^. entryName
    mtdtValWidget :: CI.CI Text -> Widget
    mtdtValWidget mtdt = do
      render <- getUrlRenderParams
      let url = render (EntryMtdtR $ WId i) [("key", CI.foldedCase mtdt)]
      Wdgs.andypfJsonWidgetPlain url
