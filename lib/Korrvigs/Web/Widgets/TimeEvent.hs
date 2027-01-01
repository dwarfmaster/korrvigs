module Korrvigs.Web.Widgets.TimeEvent (timeEventsWidget) where

import Control.Lens
import Control.Monad
import Data.List
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import Korrvigs.Entry
import Korrvigs.Metadata
import Korrvigs.Metadata.Contact
import Korrvigs.Metadata.TH
import Korrvigs.Metadata.Task
import Korrvigs.Monad
import Korrvigs.Note.Loc
import Korrvigs.Note.SQL
import Korrvigs.Utils.JSON
import Korrvigs.Utils.Opaleye
import Korrvigs.Utils.Time
import Korrvigs.Web.Backend
import Korrvigs.Web.Routes
import qualified Korrvigs.Web.Widgets as Wdgs
import Opaleye hiding (not, null)
import Yesod hiding (Attr, Field)
import Yesod.Static

mkMtdt "StickyMtdt" "sticky" [t|Bool|]

data TimeEventKind
  = Anniversary
  | ScheduledTask
  | DeadlineTask
  | Calendar

-- The two times must be less than one year appart
birthdayTimeEvents :: Day -> Day -> Handler [(TimeEventKind, Day, Widget)]
birthdayTimeEvents startDay endDay = do
  birthers <- rSelect $ do
    bdaymtdt <- selectTable entriesMetadataTable
    where_ $ bdaymtdt ^. sqlKey .== sqlStrictText (mtdtSqlName BirthDayMtdt)
    where_ $
      matchNullable (sqlBool False) cond $
        sqlJsonToText $
          toNullable $
            bdaymtdt ^. sqlValue
    bdayYear <- sqlJsonToNum <$> selectMtdt BirthYear (bdaymtdt ^. sqlEntry)
    entry <- selectTable entriesTable
    where_ $ entry ^. sqlEntryId .== bdaymtdt ^. sqlEntry
    pure (entry ^. sqlEntryName, entry ^. sqlEntryTitle, (bdayYear, bdaymtdt ^. sqlValue))
  let birthersPrepared = mapMaybe prepBirther birthers
  forM birthersPrepared $ \(nm, title, (mbyear, bday)) -> do
    let widget =
          [whamlet|
            <a href=@{EntryR (WId nm)}>
              #{title}
            $maybe byear <- mbyear
              #{mconcat [" (", T.pack (show $ ageAt byear bday), " years old on ", rdrBday bday, ")"]}
            $nothing
              #{mconcat [" (on ", rdrBday bday, ")"]}
         |]
    let BirthDay bdayMonth bdayDay = bday
    let actualDay = fromGregorian (birthYear bday) bdayMonth bdayDay
    pure (Anniversary, actualDay, widget)
  where
    prepBirther :: (Id, Maybe Text, (Maybe Double, Value)) -> Maybe (Id, Text, (Maybe Double, BirthDay))
    prepBirther (nm, Just title, (yr, bdayJS)) =
      (nm,title,) . (yr,) <$> fromJSONM bdayJS
    prepBirther _ = Nothing
    (year, month, dnum) = toGregorian startDay
    (endYear, endMonth, endDnum) = toGregorian endDay
    startBirth = renderBirthday $ BirthDay month dnum
    endBirth = renderBirthday $ BirthDay endMonth endDnum
    birthOp = if month == December then (.||) else (.&&)
    cond bday = (bday .>= sqlStrictText startBirth) `birthOp` (bday .<= sqlStrictText endBirth)
    birthYear :: BirthDay -> Year
    birthYear (BirthDay mth day) =
      if mth < month || (mth == month && day < dnum) then endYear else year
    rdrBday :: BirthDay -> Text
    rdrBday bday@(BirthDay mth day) =
      T.pack $ formatTime defaultTimeLocale "%A %d, %B" $ fromGregorian (birthYear bday) mth day
    ageAt :: Double -> BirthDay -> Integer
    ageAt byear bday@(BirthDay mth day) =
      snd $ computeAgeAt (floor byear) (Just bday) $ fromGregorian (birthYear bday) mth day

taskEvents ::
  TimeEventKind ->
  Text ->
  (NoteTaskRowGenSQL -> FieldNullable SqlTimestamptz) ->
  (Field SqlTimestamptz -> Field SqlTimestamptz -> Field SqlTimestamptz -> Select ()) ->
  (Field SqlTimestamptz -> Field SqlTimestamptz -> Field SqlTimestamptz -> Field SqlBool) ->
  Day ->
  Day ->
  Handler [(TimeEventKind, Day, Widget)]
taskEvents teKind connector focusedTime selTime selScheduled startDay endDay = do
  tz <- liftIO getCurrentTimeZone
  let startTime = ZonedTime (LocalTime startDay (TimeOfDay 0 0 0)) tz
  let endTime = ZonedTime (LocalTime (addDays 1 endDay) (TimeOfDay 0 0 0)) tz
  evs <- rSelect $ do
    tsk <- selectTaskRows
    deadline <- fromNullableSelect $ pure $ focusedTime tsk
    where_ $ matchNullable (sqlBool True) (\sch -> selScheduled sch (sqlZonedTime startTime) (sqlZonedTime endTime)) $ tsk ^. noteTaskScheduled
    selTime deadline (sqlZonedTime startTime) (sqlZonedTime endTime)
    where_ $ tsk ^. noteTaskStatus ./= sqlStrictText (renderTaskStatus TaskDone)
    where_ $ tsk ^. noteTaskStatus ./= sqlStrictText (renderTaskStatus TaskDont)
    entry <- selectTable entriesTable
    where_ $ entry ^. sqlEntryId .== tsk ^. noteTaskNote
    pure (entry ^. sqlEntryName, tsk ^. noteTaskTitle, tsk ^. noteTaskRef, tsk ^. noteTaskStatus, deadline)
  forM evs $ \(i, title :: Text, ref, status, deadline) -> do
    render <- getUrlRenderParams
    let actualStatus = fromMaybe TaskTodo $ parseStatusName status
    let (openUrl, postUrl) = renderUrl render i ref
    (h, cbw, _) <- Wdgs.checkBox actualStatus postUrl
    let checkbox = cbw >> toWidget h
    let widget =
          [whamlet|
           ^{checkbox}
           <a href=#{openUrl}>
             #{title}
           #{mconcat [connector, " ", renderTime deadline]}
         |]
    pure (teKind, zonedDay deadline, widget)
  where
    renderTime :: ZonedTime -> Text
    renderTime = T.pack . formatTime defaultTimeLocale "%R, %A %d, %B"
    renderUrl :: (Route WebData -> [(Text, Text)] -> Text) -> Id -> Maybe Text -> (Text, Route WebData)
    renderUrl render i sb =
      case parseLoc <$> sb of
        Just (Right (LocSub loc)) ->
          let openUrl = render (EntryR $ WId i) [("open", renderEmbeddedLoc (DeepEmbedLoc [], loc))]
           in (openUrl, NoteSubR (WId i) (WLoc $ LocTask $ TaskLoc loc))
        _ ->
          (render (EntryR $ WId i) [], EntryMtdtR $ WId i)

deadlineEvents :: Day -> Day -> Handler [(TimeEventKind, Day, Widget)]
deadlineEvents = taskEvents DeadlineTask "before" (view noteTaskDeadline) selTime selScheduled
  where
    selTime deadline _ endTime = where_ $ deadline .<= endTime
    selScheduled scheduled startTime _ =
      scheduled .<= addInterval startTime (sqlInterval $ CalendarDiffTime 0 (2 * nominalDay))

scheduledEvents :: Day -> Day -> Handler [(TimeEventKind, Day, Widget)]
scheduledEvents = taskEvents ScheduledTask "scheduled for" (view noteTaskScheduled) selTime (\_ _ _ -> sqlBool True)
  where
    selTime scheduled startTime _ = do
      where_ $ scheduled .<= addInterval startTime (sqlInterval $ CalendarDiffTime 0 (2 * nominalDay))

-- Select all entries with time and duration and sticky mtdt that intersect the
-- given range
calendarEvents :: Day -> Day -> Handler [(TimeEventKind, Day, Widget)]
calendarEvents start end = do
  tz <- liftIO getCurrentTimeZone
  ids <- rSelect $ do
    entry <- selectTable entriesTable
    void $ baseSelectMtdt StickyMtdt $ entry ^. sqlEntryId
    dt <- fromNullableSelect $ pure $ entry ^. sqlEntryDate
    dur <- fromNullableSelect $ pure $ entry ^. sqlEntryDuration
    where_ $ addInterval dt dur .>= sqlCmpDay tz start 0
    where_ $ dt .<= sqlCmpDay tz end 23
    pure (entry ^. sqlEntryName, entry ^. sqlEntryTitle, dt)
  pure $ prepEvent <$> ids
  where
    sqlCmpDay tz day hr =
      sqlZonedTime $ ZonedTime (LocalTime day (TimeOfDay hr 0 0)) tz
    prepEvent :: (Id, Maybe Text, ZonedTime) -> (TimeEventKind, Day, Widget)
    prepEvent (i, title, dt) = (Calendar, zonedDay dt, prepWidget i title)
    prepWidget :: Id -> Maybe Text -> Widget
    prepWidget i Nothing = [whamlet|<a href=@{EntryR $ WId i}>#{"@" <> unId i}</a>|]
    prepWidget i (Just t) = [whamlet|<a href=@{EntryR $ WId i}>#{t}</a>|]

timeWidget :: [(TimeEventKind, Day, Widget)] -> Handler Widget
timeWidget timeEvents = do
  currentDay <- utctDay <$> liftIO getCurrentTime
  let eventsWidgets = map (prepEvent currentDay) timeEventsSorted
  pure
    [whamlet|
      <ul>
        $forall widget <- eventsWidgets
          <li>
            ^{widget}
    |]
  where
    timeEventsSorted = sortBy (\t1 t2 -> compare (t1 ^. _2) (t2 ^. _2)) timeEvents
    prepEvent :: Day -> (TimeEventKind, Day, Widget) -> Widget
    prepEvent currentDay (kd, day, widget) =
      let dist = diffDays day currentDay
       in let printedDist
                | dist == 0 = "Today"
                | dist > 0 = "In " <> T.pack (show dist) <> " days"
                | otherwise = T.pack (show $ -dist) <> " days ago"
           in do
                kdWidget kd
                toWidget $ printedDist <> " "
                widget
    kdWidget :: TimeEventKind -> Widget
    kdWidget Anniversary = mkIcon "birthday"
    kdWidget ScheduledTask = mkIcon "scheduled"
    kdWidget DeadlineTask = mkIcon "deadline"
    kdWidget Calendar = mkIcon "calendar"
    mkIcon :: Text -> Widget
    mkIcon ic = [whamlet|<img .icon src=@{StaticR (StaticRoute ["icons", ic <> ".png"] [])}>|]

-- The two times must be less than one year appart
timeEventsWidget :: Day -> Day -> Handler (Maybe Widget)
timeEventsWidget startDay endDay = do
  bdays <- birthdayTimeEvents startDay endDay
  deadlines <- deadlineEvents startDay endDay
  scheduleds <- scheduledEvents startDay endDay
  calendar <- calendarEvents startDay endDay
  let allEvents = mconcat [bdays, deadlines, scheduleds, calendar]
  case allEvents of
    [] -> pure Nothing
    _ -> Just <$> timeWidget allEvents
