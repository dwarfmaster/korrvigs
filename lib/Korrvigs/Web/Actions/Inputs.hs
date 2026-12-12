module Korrvigs.Web.Actions.Inputs
  ( inputTarget,
    inputForm,
    inputTitle,
    runInput,
  )
where

import Control.Lens
import Control.Monad
import Data.Default
import qualified Data.Map as M
import Data.Maybe
import Data.Monoid
import Data.Text (Text)
import qualified Data.Text as T
import Korrvigs.Entry
import Korrvigs.Metadata
import Korrvigs.Metadata.Inputs
import Korrvigs.Monad.Metadata
import Korrvigs.Monad.Nix
import Korrvigs.Query
import Korrvigs.Web.Actions.Defs
import Korrvigs.Web.Backend
import Yesod

inputTarget :: ActionTarget -> ActionCond
inputTarget (TargetEntry _) =
  ActCondQuery $ def & queryMtdt .~ [(mtdtSqlName InputMtdt, AnyQuery)]
inputTarget _ = ActCondNever

data OnInput
  = OnAllInputs
  | OnInput Text
  deriving (Eq, Ord, Show)

data InputAction
  = UpdateOnly
  | UpdateAndStore
  | StoreLazy
  | StoreForce
  deriving (Eq, Ord, Show, Enum, Bounded)

inputForm :: ActionTarget -> Handler (AForm Handler (OnInput, InputAction))
inputForm (TargetEntry entry) = do
  inputs <- fromMaybe M.empty <$> rSelectMtdt InputMtdt (entry ^. entryId)
  let inputNames = M.keys inputs
  let inputOpts = Option "*" OnAllInputs "0" : (mkInputOpt <$> zip [1 ..] inputNames)
  let selectInput = selectField $ pure $ mkOptionList inputOpts
  let actionOpts = mkActionOpt <$> [minBound .. maxBound]
  let selectAction = selectField $ pure $ mkOptionList actionOpts
  pure $
    (,)
      <$> areq selectInput "Input" Nothing
      <*> areq selectAction "Action" (Just StoreLazy)
  where
    mkInputOpt :: (Int, Text) -> Option OnInput
    mkInputOpt (i, input) = Option input (OnInput input) $ T.pack (show i)
    mkActionOpt :: InputAction -> Option InputAction
    mkActionOpt act = Option (displayAction act) act $ T.pack $ show $ fromEnum act
    displayAction UpdateOnly = "Update only"
    displayAction UpdateAndStore = "Update"
    displayAction StoreLazy = "Store"
    displayAction StoreForce = "Re-download"
inputForm _ = pure $ pure (OnAllInputs, UpdateOnly)

inputTitle :: ActionTarget -> Text
inputTitle = const "Update input"

runInput :: (OnInput, InputAction) -> ActionTarget -> Handler ActionReaction
runInput (on, act) (TargetEntry entry) = do
  inputs <- fromMaybe M.empty <$> rSelectMtdt InputMtdt (entry ^. entryId)
  let targetInputs = case on of
        OnAllInputs -> M.keys inputs
        OnInput input -> [input]
  upds <- forM targetInputs $ \inputName -> case M.lookup inputName inputs of
    Nothing -> pure (id, "No input named " <> inputName)
    Just input -> do
      ninput <- runOnInput (mkInputName (entry ^. entryName) inputName) input act
      pure (M.insert inputName ninput, actVerb act <> " " <> inputName)
  let ninputs = appEndo (mconcat $ Endo . fst <$> upds) inputs
  updateMetadata entry (M.singleton (mtdtSqlName InputMtdt) (toJSON ninputs)) []
  updateNixRoots
  pure $
    def
      & reactMsg
        ?~ [shamlet|
    <ul>
      $forall (_,txt) <- upds
        <li>
          #{txt}
  |]
  where
    actVerb UpdateOnly = "Updated"
    actVerb UpdateAndStore = "Updated and downloaded"
    actVerb StoreLazy = "Redownloaded if absent"
    actVerb StoreForce = "Redownloaded"
runInput _ _ = pure def

runOnInput :: Text -> Input -> InputAction -> Handler Input
runOnInput _ input UpdateOnly = updatePlainUrl input
runOnInput nm input UpdateAndStore = lazyDownloadInput nm =<< updatePlainUrl input
runOnInput nm input StoreLazy = lazyDownloadInput nm input
runOnInput nm input StoreForce = downloadInput nm input
