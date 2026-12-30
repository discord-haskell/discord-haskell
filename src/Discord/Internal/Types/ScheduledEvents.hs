{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE DeriveDataTypeable #-}

-- | Structures pertaining to Discord Scheduled Events
module Discord.Internal.Types.ScheduledEvents where

import           Data.Aeson                     ( (.:)
                                                , (.:!)
                                                , (.:?)
                                                , (.=)
                                                , FromJSON(parseJSON)
                                                , ToJSON(toJSON)
                                                , Value(Null, Number, String)
                                                , object
                                                , withObject
                                                , withText
                                                )
import           Data.Aeson.Types               ( Parser )
import qualified Data.ByteString               as B
import           Data.Data                      ( Data )
import           Data.Default                   ( Default(def) )
import qualified Data.Text                     as T
import qualified Data.Text.Encoding            as T
import           Data.Time                      ( UTCTime )
import           Discord.Internal.Types.Prelude ( ChannelId
                                                , GuildId
                                                , InternalDiscordEnum
                                                  ( discordTypeParseJSON
                                                  , discordTypeStartValue
                                                  , fromDiscordType
                                                  )
                                                , ScheduledEventEntityId
                                                , ScheduledEventId
                                                , UserId
                                                , (.==)
                                                , (.=?)
                                                , objectFromMaybes
                                                )
import           Discord.Internal.Types.User    ( GuildMember
                                                , User
                                                )



-- | The ScheduledEvent data structure
data ScheduledEvent
  = ScheduledEventStage
      { scheduledEventStageId :: ScheduledEventId
      , scheduledEventStageGuildId :: GuildId
      , scheduledEventStageChannelId :: ChannelId
      , scheduledEventStageCreatorId :: Maybe UserId
      , scheduledEventStageName :: T.Text
      , scheduledEventStageDescription :: Maybe T.Text
      , scheduledEventStageStartTime :: UTCTime
      , scheduledEventStageEndTime :: Maybe UTCTime
      , scheduledEventStagePrivacyLevel :: ScheduledEventPrivacyLevel
      , scheduledEventStageStatus :: ScheduledEventStatus
      , scheduledEventStageEntityId :: Maybe ScheduledEventEntityId
      , scheduledEventStageCreator :: Maybe User
      , scheduledEventStageUserCount :: Maybe Integer
      , scheduledEventStageImage :: Maybe ScheduledEventImageHash
      , scheduledEventStageRecurrenceRule :: Maybe ScheduledEventRecurrenceRule
      }
  | ScheduledEventVoice
      { scheduledEventVoiceId :: ScheduledEventId
      , scheduledEventVoiceGuildId :: GuildId
      , scheduledEventVoiceChannelId :: ChannelId
      , scheduledEventVoiceCreatorId :: Maybe UserId
      , scheduledEventVoiceName :: T.Text
      , scheduledEventVoiceDescription :: Maybe T.Text
      , scheduledEventVoiceStartTime :: UTCTime
      , scheduledEventVoiceEndTime :: Maybe UTCTime
      , scheduledEventVoicePrivacyLevel :: ScheduledEventPrivacyLevel
      , scheduledEventVoiceStatus :: ScheduledEventStatus
      , scheduledEventVoiceEntityId :: Maybe ScheduledEventEntityId
      , scheduledEventVoiceCreator :: Maybe User
      , scheduledEventVoiceUserCount :: Maybe Integer
      , scheduledEventVoiceImage :: Maybe ScheduledEventImageHash
      , scheduledEventVoiceRecurrenceRule :: Maybe ScheduledEventRecurrenceRule
      }
  | ScheduledEventExternal
      { scheduledEventExternalId :: ScheduledEventId
      , scheduledEventExternalGuildId :: GuildId
      , scheduledEventExternalLocation :: T.Text
      , scheduledEventExternalCreatorId :: Maybe UserId
      , scheduledEventExternalName :: T.Text
      , scheduledEventExternalDescription :: Maybe T.Text
      , scheduledEventExternalStartTime :: UTCTime
      , scheduledEventExternalEndTime :: UTCTime
      , scheduledEventExternalPrivacyLevel :: ScheduledEventPrivacyLevel
      , scheduledEventExternalStatus :: ScheduledEventStatus
      , scheduledEventExternalEntityId :: Maybe ScheduledEventEntityId
      , scheduledEventExternalCreator :: Maybe User
      , scheduledEventExternalUserCount :: Maybe Integer
      , scheduledEventExternalImage :: Maybe ScheduledEventImageHash
      , scheduledEventExternalRecurrenceRule :: Maybe ScheduledEventRecurrenceRule
      }
  deriving (Show, Eq, Read)

instance ToJSON ScheduledEvent where
  toJSON ScheduledEventStage {..} = objectFromMaybes
      [ "id"                   .== scheduledEventStageId
      , "guild_id"             .== scheduledEventStageGuildId
      , "channel_id"           .== scheduledEventStageChannelId
      , "creator_id"           .=? scheduledEventStageCreatorId
      , "name"                 .== scheduledEventStageName
      , "description"          .=? scheduledEventStageDescription
      , "scheduled_start_time" .== scheduledEventStageStartTime
      , "scheduled_end_time"   .=? scheduledEventStageEndTime
      , "privacy_level"        .== scheduledEventStagePrivacyLevel
      , "status"               .== scheduledEventStageStatus
      , "entity_type"          .== Number 1
      , "entity_id"            .=? scheduledEventStageEntityId
      , "creator"              .=? scheduledEventStageCreator
      , "user_count"           .=? scheduledEventStageUserCount
      , "image"                .=? scheduledEventStageImage
      , "recurrence_rule"      .=? scheduledEventStageRecurrenceRule
      ]
  toJSON ScheduledEventVoice {..} = objectFromMaybes
      [ "id"                   .== scheduledEventVoiceId
      , "guild_id"             .== scheduledEventVoiceGuildId
      , "channel_id"           .== scheduledEventVoiceChannelId
      , "creator_id"           .=? scheduledEventVoiceCreatorId
      , "name"                 .== scheduledEventVoiceName
      , "description"          .=? scheduledEventVoiceDescription
      , "scheduled_start_time" .== scheduledEventVoiceStartTime
      , "scheduled_end_time"   .=? scheduledEventVoiceEndTime
      , "privacy_level"        .== scheduledEventVoicePrivacyLevel
      , "status"               .== scheduledEventVoiceStatus
      , "entity_type"          .== Number 2
      , "entity_id"            .=? scheduledEventVoiceEntityId
      , "creator"              .=? scheduledEventVoiceCreator
      , "user_count"           .=? scheduledEventVoiceUserCount
      , "image"                .=? scheduledEventVoiceImage
      , "recurrence_rule"      .=? scheduledEventVoiceRecurrenceRule
      ]
  toJSON ScheduledEventExternal {..} = objectFromMaybes
      [ "id"                   .== scheduledEventExternalId
      , "guild_id"             .== scheduledEventExternalGuildId
      , "creator_id"           .=? scheduledEventExternalCreatorId
      , "name"                 .== scheduledEventExternalName
      , "description"          .=? scheduledEventExternalDescription
      , "scheduled_start_time" .== scheduledEventExternalStartTime
      , "scheduled_end_time"   .== scheduledEventExternalEndTime
      , "privacy_level"        .== scheduledEventExternalPrivacyLevel
      , "status"               .== scheduledEventExternalStatus
      , "entity_type"          .== Number 3
      , "entity_id"            .=? scheduledEventExternalEntityId
      , "creator"              .=? scheduledEventExternalCreator
      , "user_count"           .=? scheduledEventExternalUserCount
      , "image"                .=? scheduledEventExternalImage
      , "recurrence_rule"      .=? scheduledEventExternalRecurrenceRule
      , "entity_metadata"
         .== object ["location" .= toJSON scheduledEventExternalLocation]
      ]


instance FromJSON ScheduledEvent where
  parseJSON = withObject
    "ScheduledEvent"
    (\v -> do
      setype <- v .: "entity_type" :: Parser Int
      seid   <- v .: "id"
      segid  <- v .: "guild_id"
      secrid <- v .:? "creator_id"
      sename <- v .: "name"
      sedesc <- v .:? "description"
      sest   <- v .: "scheduled_start_time"
      sepl   <- v .: "privacy_level" :: Parser ScheduledEventPrivacyLevel
      sestat <- v .: "status" :: Parser ScheduledEventStatus
      seeid  <- v .:? "entity_id"
      secrea <- v .:? "creator"
      seuc   <- v .:? "user_count"
      seim   <- v .:? "image"
      serr   <- v .:? "recurrence_rule"

      case setype of
        1 -> do
          sechid <- v .: "channel_id"
          seet   <- v .:? "scheduled_end_time"
          return $ ScheduledEventStage seid
                                       segid
                                       sechid
                                       secrid
                                       sename
                                       sedesc
                                       sest
                                       seet
                                       sepl
                                       sestat
                                       seeid
                                       secrea
                                       seuc
                                       seim
                                       serr
        2 -> do
          sechid <- v .: "channel_id"
          seet   <- v .:? "scheduled_end_time"
          return $ ScheduledEventVoice seid
                                       segid
                                       sechid
                                       secrid
                                       sename
                                       sedesc
                                       sest
                                       seet
                                       sepl
                                       sestat
                                       seeid
                                       secrea
                                       seuc
                                       seim
                                       serr
        3 -> do
          semeta <- v .: "entity_metadata"
          seloc  <- withObject "entity_metadata" (.: "location") semeta
          seet   <- v .: "scheduled_end_time"
          return $ ScheduledEventExternal seid
                                          segid
                                          seloc
                                          secrid
                                          sename
                                          sedesc
                                          sest
                                          seet
                                          sepl
                                          sestat
                                          seeid
                                          secrea
                                          seuc
                                          seim
                                          serr
        _ -> error "unreachable"
    )

-- | The privacy level of a scheduled event
data ScheduledEventPrivacyLevel = ScheduledEventPrivacyLevelGuildOnly
  deriving (Show, Read, Eq, Ord, Data)

instance InternalDiscordEnum ScheduledEventPrivacyLevel where
  discordTypeStartValue = ScheduledEventPrivacyLevelGuildOnly
  fromDiscordType ScheduledEventPrivacyLevelGuildOnly = 2

instance ToJSON ScheduledEventPrivacyLevel where
  toJSON = toJSON . fromDiscordType

instance FromJSON ScheduledEventPrivacyLevel where
  parseJSON = discordTypeParseJSON "ScheduledEventPrivacyLevel"

-- | The Status of a Scheduled Event
data ScheduledEventStatus
  = ScheduledEventStatusScheduled
  | ScheduledEventStatusActive
  | ScheduledEventStatusCompleted
  | ScheduledEventStatusCancelled
  deriving (Show, Read, Eq, Ord, Data)

instance InternalDiscordEnum ScheduledEventStatus where
  discordTypeStartValue = ScheduledEventStatusScheduled
  fromDiscordType ScheduledEventStatusScheduled = 1
  fromDiscordType ScheduledEventStatusActive    = 2
  fromDiscordType ScheduledEventStatusCompleted = 3
  fromDiscordType ScheduledEventStatusCancelled = 4

instance ToJSON ScheduledEventStatus where
  toJSON = toJSON . fromDiscordType

instance FromJSON ScheduledEventStatus where
  parseJSON = discordTypeParseJSON "ScheduledEventStatus"

-- | How often a scheduled event recurs. Clients cannot set the end, the days of the year, or the
-- count, so creating and modifying take a t'CreateScheduledEventRecurrenceRule'.
--
-- See <https://discord.com/developers/docs/resources/guild-scheduled-event#guild-scheduled-event-recurrence-rule-object>
data ScheduledEventRecurrenceRule = ScheduledEventRecurrenceRule
  { scheduledEventRecurrenceRuleStart      :: UTCTime
  , scheduledEventRecurrenceRuleEnd        :: Maybe UTCTime
  , scheduledEventRecurrenceRuleFrequency  :: ScheduledEventRecurrenceRuleFrequency
  , scheduledEventRecurrenceRuleInterval   :: Integer
  , scheduledEventRecurrenceRuleByWeekday  :: Maybe [ScheduledEventRecurrenceRuleWeekday]
  , scheduledEventRecurrenceRuleByNWeekday :: Maybe [ScheduledEventRecurrenceRuleNWeekday]
  , scheduledEventRecurrenceRuleByMonth    :: Maybe [ScheduledEventRecurrenceRuleMonth]
  , scheduledEventRecurrenceRuleByMonthDay :: Maybe [Integer]
  , scheduledEventRecurrenceRuleByYearDay  :: Maybe [Integer]
  , scheduledEventRecurrenceRuleCount      :: Maybe Integer
  } deriving (Show, Read, Eq, Ord)

instance ToJSON ScheduledEventRecurrenceRule where
  toJSON ScheduledEventRecurrenceRule {..} = object
      [ "start"        .= scheduledEventRecurrenceRuleStart
      , "end"          .= scheduledEventRecurrenceRuleEnd
      , "frequency"    .= scheduledEventRecurrenceRuleFrequency
      , "interval"     .= scheduledEventRecurrenceRuleInterval
      , "by_weekday"   .= scheduledEventRecurrenceRuleByWeekday
      , "by_n_weekday" .= scheduledEventRecurrenceRuleByNWeekday
      , "by_month"     .= scheduledEventRecurrenceRuleByMonth
      , "by_month_day" .= scheduledEventRecurrenceRuleByMonthDay
      , "by_year_day"  .= scheduledEventRecurrenceRuleByYearDay
      , "count"        .= scheduledEventRecurrenceRuleCount
      ]

instance FromJSON ScheduledEventRecurrenceRule where
  parseJSON = withObject
    "ScheduledEventRecurrenceRule"
    (\v ->
      ScheduledEventRecurrenceRule
        <$> v .:  "start"
        <*> v .:? "end"
        <*> v .:  "frequency"
        <*> v .:  "interval"
        <*> v .:? "by_weekday"
        <*> v .:? "by_n_weekday"
        <*> v .:? "by_month"
        <*> v .:? "by_month_day"
        <*> v .:? "by_year_day"
        <*> v .:? "count"
    )

-- | The recurrence rule to give a scheduled event. Discord takes at most one of the weekdays, the
-- n-th weekdays, and the month with its day, and limits each further.
--
-- See <https://discord.com/developers/docs/resources/guild-scheduled-event#guild-scheduled-event-recurrence-rule-object>
data CreateScheduledEventRecurrenceRule = CreateScheduledEventRecurrenceRule
  { createScheduledEventRecurrenceRuleStart      :: UTCTime
  , createScheduledEventRecurrenceRuleFrequency  :: ScheduledEventRecurrenceRuleFrequency
  , createScheduledEventRecurrenceRuleInterval   :: Integer
  , createScheduledEventRecurrenceRuleByWeekday  :: Maybe [ScheduledEventRecurrenceRuleWeekday]
  , createScheduledEventRecurrenceRuleByNWeekday :: Maybe [ScheduledEventRecurrenceRuleNWeekday]
  , createScheduledEventRecurrenceRuleByMonth    :: Maybe [ScheduledEventRecurrenceRuleMonth]
  , createScheduledEventRecurrenceRuleByMonthDay :: Maybe [Integer]
  } deriving (Show, Read, Eq, Ord)

instance ToJSON CreateScheduledEventRecurrenceRule where
  toJSON CreateScheduledEventRecurrenceRule {..} = object
      [ "start"        .= createScheduledEventRecurrenceRuleStart
      , "frequency"    .= createScheduledEventRecurrenceRuleFrequency
      , "interval"     .= createScheduledEventRecurrenceRuleInterval
      , "by_weekday"   .= createScheduledEventRecurrenceRuleByWeekday
      , "by_n_weekday" .= createScheduledEventRecurrenceRuleByNWeekday
      , "by_month"     .= createScheduledEventRecurrenceRuleByMonth
      , "by_month_day" .= createScheduledEventRecurrenceRuleByMonthDay
      ]

instance FromJSON CreateScheduledEventRecurrenceRule where
  parseJSON = withObject
    "CreateScheduledEventRecurrenceRule"
    (\v ->
      CreateScheduledEventRecurrenceRule
        <$> v .:  "start"
        <*> v .:  "frequency"
        <*> v .:  "interval"
        <*> v .:? "by_weekday"
        <*> v .:? "by_n_weekday"
        <*> v .:? "by_month"
        <*> v .:? "by_month_day"
    )

-- | The unit that a recurrence rule's interval counts
data ScheduledEventRecurrenceRuleFrequency
  = ScheduledEventRecurrenceRuleFrequencyYearly
  | ScheduledEventRecurrenceRuleFrequencyMonthly
  | ScheduledEventRecurrenceRuleFrequencyWeekly
  | ScheduledEventRecurrenceRuleFrequencyDaily
  deriving (Show, Read, Eq, Ord, Data)

instance InternalDiscordEnum ScheduledEventRecurrenceRuleFrequency where
  discordTypeStartValue = ScheduledEventRecurrenceRuleFrequencyYearly
  fromDiscordType ScheduledEventRecurrenceRuleFrequencyYearly  = 0
  fromDiscordType ScheduledEventRecurrenceRuleFrequencyMonthly = 1
  fromDiscordType ScheduledEventRecurrenceRuleFrequencyWeekly  = 2
  fromDiscordType ScheduledEventRecurrenceRuleFrequencyDaily   = 3

instance ToJSON ScheduledEventRecurrenceRuleFrequency where
  toJSON = toJSON . fromDiscordType

instance FromJSON ScheduledEventRecurrenceRuleFrequency where
  parseJSON = discordTypeParseJSON "ScheduledEventRecurrenceRuleFrequency"

-- | A day of the week in a recurrence rule
data ScheduledEventRecurrenceRuleWeekday
  = ScheduledEventRecurrenceRuleWeekdayMonday
  | ScheduledEventRecurrenceRuleWeekdayTuesday
  | ScheduledEventRecurrenceRuleWeekdayWednesday
  | ScheduledEventRecurrenceRuleWeekdayThursday
  | ScheduledEventRecurrenceRuleWeekdayFriday
  | ScheduledEventRecurrenceRuleWeekdaySaturday
  | ScheduledEventRecurrenceRuleWeekdaySunday
  deriving (Show, Read, Eq, Ord, Data)

instance InternalDiscordEnum ScheduledEventRecurrenceRuleWeekday where
  discordTypeStartValue = ScheduledEventRecurrenceRuleWeekdayMonday
  fromDiscordType ScheduledEventRecurrenceRuleWeekdayMonday    = 0
  fromDiscordType ScheduledEventRecurrenceRuleWeekdayTuesday   = 1
  fromDiscordType ScheduledEventRecurrenceRuleWeekdayWednesday = 2
  fromDiscordType ScheduledEventRecurrenceRuleWeekdayThursday  = 3
  fromDiscordType ScheduledEventRecurrenceRuleWeekdayFriday    = 4
  fromDiscordType ScheduledEventRecurrenceRuleWeekdaySaturday  = 5
  fromDiscordType ScheduledEventRecurrenceRuleWeekdaySunday    = 6

instance ToJSON ScheduledEventRecurrenceRuleWeekday where
  toJSON = toJSON . fromDiscordType

instance FromJSON ScheduledEventRecurrenceRuleWeekday where
  parseJSON = discordTypeParseJSON "ScheduledEventRecurrenceRuleWeekday"

-- | A weekday in one week of a month, such as the fourth Wednesday
data ScheduledEventRecurrenceRuleNWeekday = ScheduledEventRecurrenceRuleNWeekday
  { scheduledEventRecurrenceRuleNWeekdayN   :: Integer -- ^ The week, 1 to 5
  , scheduledEventRecurrenceRuleNWeekdayDay :: ScheduledEventRecurrenceRuleWeekday
  } deriving (Show, Read, Eq, Ord)

instance ToJSON ScheduledEventRecurrenceRuleNWeekday where
  toJSON ScheduledEventRecurrenceRuleNWeekday {..} = object
      [ "n"   .= scheduledEventRecurrenceRuleNWeekdayN
      , "day" .= scheduledEventRecurrenceRuleNWeekdayDay
      ]

instance FromJSON ScheduledEventRecurrenceRuleNWeekday where
  parseJSON = withObject
    "ScheduledEventRecurrenceRuleNWeekday"
    (\v -> ScheduledEventRecurrenceRuleNWeekday <$> v .: "n" <*> v .: "day")

-- | A month in a recurrence rule
data ScheduledEventRecurrenceRuleMonth
  = ScheduledEventRecurrenceRuleMonthJanuary
  | ScheduledEventRecurrenceRuleMonthFebruary
  | ScheduledEventRecurrenceRuleMonthMarch
  | ScheduledEventRecurrenceRuleMonthApril
  | ScheduledEventRecurrenceRuleMonthMay
  | ScheduledEventRecurrenceRuleMonthJune
  | ScheduledEventRecurrenceRuleMonthJuly
  | ScheduledEventRecurrenceRuleMonthAugust
  | ScheduledEventRecurrenceRuleMonthSeptember
  | ScheduledEventRecurrenceRuleMonthOctober
  | ScheduledEventRecurrenceRuleMonthNovember
  | ScheduledEventRecurrenceRuleMonthDecember
  deriving (Show, Read, Eq, Ord, Data)

instance InternalDiscordEnum ScheduledEventRecurrenceRuleMonth where
  discordTypeStartValue = ScheduledEventRecurrenceRuleMonthJanuary
  fromDiscordType ScheduledEventRecurrenceRuleMonthJanuary   = 1
  fromDiscordType ScheduledEventRecurrenceRuleMonthFebruary  = 2
  fromDiscordType ScheduledEventRecurrenceRuleMonthMarch     = 3
  fromDiscordType ScheduledEventRecurrenceRuleMonthApril     = 4
  fromDiscordType ScheduledEventRecurrenceRuleMonthMay       = 5
  fromDiscordType ScheduledEventRecurrenceRuleMonthJune      = 6
  fromDiscordType ScheduledEventRecurrenceRuleMonthJuly      = 7
  fromDiscordType ScheduledEventRecurrenceRuleMonthAugust    = 8
  fromDiscordType ScheduledEventRecurrenceRuleMonthSeptember = 9
  fromDiscordType ScheduledEventRecurrenceRuleMonthOctober   = 10
  fromDiscordType ScheduledEventRecurrenceRuleMonthNovember  = 11
  fromDiscordType ScheduledEventRecurrenceRuleMonthDecember  = 12

instance ToJSON ScheduledEventRecurrenceRuleMonth where
  toJSON = toJSON . fromDiscordType

instance FromJSON ScheduledEventRecurrenceRuleMonth where
  parseJSON = discordTypeParseJSON "ScheduledEventRecurrenceRuleMonth"

-- | The hash of the cover image of a ScheduledEvent
type ScheduledEventImageHash = T.Text

-- | The type of images that can be uploaded
data CreateScheduledEventImageUploadType
  = CreateScheduledEventImageUploadTypeJPG
  | CreateScheduledEventImageUploadTypePNG
  | CreateScheduledEventImageUploadTypeGIF
  deriving (Show, Read, Eq, Ord)

-- | The required information to add a cover image to a Scheduled Event
data CreateScheduledEventImage
  = -- | A string sent as it is. Discord takes image data there, not a web address: a data URI, as
    -- in @data:%MIME%;base64,%DATA%@, of a JPG, PNG or GIF.
    CreateScheduledEventImageURL T.Text
  | -- | The bytes of a JPG, PNG or GIF, already encoded in base64, which are sent as a data URI.
    CreateScheduledEventImageUpload CreateScheduledEventImageUploadType B.ByteString
  deriving (Show, Read, Eq, Ord)

instance ToJSON CreateScheduledEventImage where
  toJSON (CreateScheduledEventImageURL u) = String u
  toJSON (CreateScheduledEventImageUpload typ bs) =
    String
      $  "data:"
      <> (case typ of
           CreateScheduledEventImageUploadTypeJPG -> "image/jpeg"
           CreateScheduledEventImageUploadTypePNG -> "image/png"
           CreateScheduledEventImageUploadTypeGIF -> "image/gif"
         )
      <> ";base64,"
      <> T.decodeUtf8 bs

instance FromJSON CreateScheduledEventImage where
  parseJSON =
    withText "CreateScheduledEventImage" (return . CreateScheduledEventImageURL)

-- | Data required to create a Scheduled Event
data CreateScheduledEventData
  = CreateScheduledEventDataStage
      { createScheduleEventDataStageChannelId :: ChannelId
      , createScheduleEventDataStageName :: T.Text
      , createScheduleEventDataStagePrivacyLevel :: ScheduledEventPrivacyLevel
      , createScheduleEventDataStageStartTime :: UTCTime
      , createScheduleEventDataStageEndTime :: Maybe UTCTime
      , createScheduleEventDataStageDescription :: Maybe T.Text
      , createScheduleEventDataStageImage :: Maybe CreateScheduledEventImage
      , createScheduleEventDataStageRecurrenceRule :: Maybe CreateScheduledEventRecurrenceRule
      }
  | CreateScheduledEventDataVoice
      { createScheduleEventDataVoiceChannelId :: ChannelId
      , createScheduleEventDataVoiceName :: T.Text
      , createScheduleEventDataVoicePrivacyLevel :: ScheduledEventPrivacyLevel
      , createScheduleEventDataVoiceStartTime :: UTCTime
      , createScheduleEventDataVoiceEndTime :: Maybe UTCTime
      , createScheduleEventDataVoiceDescription :: Maybe T.Text
      , createScheduleEventDataVoiceImage :: Maybe CreateScheduledEventImage
      , createScheduleEventDataVoiceRecurrenceRule :: Maybe CreateScheduledEventRecurrenceRule
      }
  | CreateScheduledEventDataExternal
      { createScheduleEventDataExternalLocation :: T.Text
      , createScheduleEventDataExternalName :: T.Text
      , createScheduleEventDataExternalPrivacyLevel :: ScheduledEventPrivacyLevel
      , createScheduleEventDataExternalStartTime :: UTCTime
      , createScheduleEventDataExternalEndTime :: UTCTime
      , createScheduleEventDataExternalDescription :: Maybe T.Text
      , createScheduleEventDataExternalImage :: Maybe CreateScheduledEventImage
      , createScheduleEventDataExternalRecurrenceRule :: Maybe CreateScheduledEventRecurrenceRule
      }

instance ToJSON CreateScheduledEventData where
  toJSON CreateScheduledEventDataStage {..} = objectFromMaybes
      [ "channel_id"           .== createScheduleEventDataStageChannelId
      , "name"                 .== createScheduleEventDataStageName
      , "privacy_level"        .== createScheduleEventDataStagePrivacyLevel
      , "scheduled_start_time" .== createScheduleEventDataStageStartTime
      , "scheduled_end_time"   .=? createScheduleEventDataStageEndTime
      , "description"          .=? createScheduleEventDataStageDescription
      , "entity_type"          .== Number 1
      , "image"                .=? createScheduleEventDataStageImage
      , "recurrence_rule"      .=? createScheduleEventDataStageRecurrenceRule
      ]
  toJSON CreateScheduledEventDataVoice {..} = objectFromMaybes
      [ "channel_id"           .== createScheduleEventDataVoiceChannelId
      , "name"                 .== createScheduleEventDataVoiceName
      , "privacy_level"        .== createScheduleEventDataVoicePrivacyLevel
      , "scheduled_start_time" .== createScheduleEventDataVoiceStartTime
      , "scheduled_end_time"   .=? createScheduleEventDataVoiceEndTime
      , "description"          .=? createScheduleEventDataVoiceDescription
      , "entity_type"          .== Number 2
      , "image"                .=? createScheduleEventDataVoiceImage
      , "recurrence_rule"      .=? createScheduleEventDataVoiceRecurrenceRule
      ]
  toJSON CreateScheduledEventDataExternal {..} = objectFromMaybes
      [ "entity_metadata"
         .== object ["location" .= createScheduleEventDataExternalLocation]
      , "name"                 .== createScheduleEventDataExternalName
      , "privacy_level"        .== createScheduleEventDataExternalPrivacyLevel
      , "scheduled_start_time" .== createScheduleEventDataExternalStartTime
      , "scheduled_end_time"   .== createScheduleEventDataExternalEndTime
      , "description"          .=? createScheduleEventDataExternalDescription
      , "entity_type"          .== Number 3
      , "image"                .=? createScheduleEventDataExternalImage
      , "recurrence_rule"      .=? createScheduleEventDataExternalRecurrenceRule
      ]

instance FromJSON CreateScheduledEventData where
  parseJSON = withObject
    "CreateScheduledEventData"
    (\v -> do
      t       <- v .: "entity_type" :: Parser Int
      csename <- v .: "name"
      csepl   <- v .: "privacy_level"
      csest   <- v .: "scheduled_start_time"
      csedesc <- v .:? "description"
      cseimg  <- v .:? "image"
      cserr   <- v .:? "recurrence_rule"

      case t of
        1 -> do
          csecid <- v .: "channel_id"
          cseet  <- v .:? "scheduled_end_time"
          return $ CreateScheduledEventDataStage csecid
                                                 csename
                                                 csepl
                                                 csest
                                                 cseet
                                                 csedesc
                                                 cseimg
                                                 cserr
        2 -> do
          csecid <- v .: "channel_id"
          cseet  <- v .:? "scheduled_end_time"
          return $ CreateScheduledEventDataVoice csecid
                                                 csename
                                                 csepl
                                                 csest
                                                 cseet
                                                 csedesc
                                                 cseimg
                                                 cserr
        3 -> do
          csemeta <- v .: "entity_metadata"
          cseloc  <- withObject "entity_metadata" (.: "location") csemeta
          cseet   <- v .: "scheduled_end_time"
          return $ CreateScheduledEventDataExternal cseloc
                                                    csename
                                                    csepl
                                                    csest
                                                    cseet
                                                    csedesc
                                                    cseimg
                                                    cserr
        _ -> error "unreachable"
    )


-- | The type of ScheduledEvent, used in 'ModifyScheduledEventData'
data ScheduledEventType
  = ScheduledEventTypeStage
  | ScheduledEventTypeVoice
  | ScheduledEventTypeExternal
  deriving (Show, Read, Ord, Eq, Data)

instance InternalDiscordEnum ScheduledEventType where
  discordTypeStartValue = ScheduledEventTypeStage
  fromDiscordType ScheduledEventTypeStage    = 1
  fromDiscordType ScheduledEventTypeVoice    = 2
  fromDiscordType ScheduledEventTypeExternal = 3

instance FromJSON ScheduledEventType where
  parseJSON = discordTypeParseJSON "ScheduledEventType"

instance ToJSON ScheduledEventType where
  toJSON = toJSON . fromDiscordType

-- | Data required to issue a Modify Scheduled Event request
-- This isnt fully type-safe, and can allow for boggus requests but I don't
-- know of any sane solution to this
data ModifyScheduledEventData = ModifyScheduledEventData
  { modifyScheduledEventDataChannelId    :: Maybe (Maybe ChannelId)
  , modifyScheduledEventDataLocation     :: Maybe (Maybe T.Text)
  , modifyScheduledEventDataName         :: Maybe T.Text
  , modifyScheduledEventDataPrivacyLevel :: Maybe ScheduledEventPrivacyLevel
  , modifyScheduledEventDataStartTime    :: Maybe UTCTime
  , modifyScheduledEventDataEndTime      :: Maybe UTCTime
  , modifyScheduledEventDataDescription  :: Maybe (Maybe T.Text)
  , modifyScheduledEventDataType         :: Maybe ScheduledEventType
  , modifyScheduledEventDataStatus       :: Maybe ScheduledEventStatus
  , modifyScheduledEventDataImage        :: Maybe CreateScheduledEventImage
  , modifyScheduledEventDataRecurrenceRule :: Maybe (Maybe CreateScheduledEventRecurrenceRule)
    -- ^ @Just Nothing@ clears the rule
  }

instance Default ModifyScheduledEventData where
  def = ModifyScheduledEventData Nothing
                                 Nothing
                                 Nothing
                                 Nothing
                                 Nothing
                                 Nothing
                                 Nothing
                                 Nothing
                                 Nothing
                                 Nothing
                                 Nothing

instance ToJSON ModifyScheduledEventData where
  toJSON ModifyScheduledEventData {..} = objectFromMaybes
      [ "channel_id"           .=? modifyScheduledEventDataChannelId
      , "entity_metadata"      .=? loc
      , "name"                 .=? modifyScheduledEventDataName
      , "privacy_level"        .=? modifyScheduledEventDataPrivacyLevel
      , "scheduled_start_time" .=? modifyScheduledEventDataStartTime
      , "scheduled_end_time"   .=? modifyScheduledEventDataEndTime
      , "description"          .=? modifyScheduledEventDataDescription
      , "entity_type"          .=? modifyScheduledEventDataType
      , "status"               .=? modifyScheduledEventDataStatus
      , "image"                .=? modifyScheduledEventDataImage
      , "recurrence_rule"      .=? modifyScheduledEventDataRecurrenceRule
      ]
   where
    loc = case modifyScheduledEventDataLocation of
      Nothing      -> Nothing
      Just Nothing -> Just Null
      Just loc'    -> Just $ object [("location", toJSON loc')]

instance FromJSON ModifyScheduledEventData where
  parseJSON = withObject
    "ModifyScheduledEventData"
    (\v -> do
      -- The trivial fields
      msename  <- v .:? "name"
      msest    <- v .:? "scheduled_start_time"
      mseet    <- v .:? "scheduled_end_time"
      msetype  <- v .:? "entity_type"
      msepl    <- v .:? "privacy_level"
      msestat  <- v .:? "status"
      mseimg   <- v .:? "image"

      -- The not so trivial ones
      msecid'  <- v .:! "channel_id"
      mseloc'  <- v .:! "entity_metadata"
      msedesc' <- v .:! "description"
      mserr    <- v .:! "recurrence_rule"

      -- Extract the values
      msecid   <- case msecid' of
        Nothing   -> return Nothing
        Just Null -> return $ Just Nothing
        Just x    -> do
          x' <- parseJSON x
          return $ Just x'

      mseloc <- case mseloc' of
        Nothing   -> return Nothing
        Just Null -> return $ Just Nothing
        Just x    -> do
          x' <- withObject "entity_metadata" (.: "location") x
          return $ Just x'

      msedesc <- case msedesc' of
        Nothing   -> return Nothing
        Just Null -> return $ Just Nothing
        Just x    -> do
          x' <- parseJSON x
          return $ Just x'

      return $ ModifyScheduledEventData
        { modifyScheduledEventDataChannelId    = msecid
        , modifyScheduledEventDataLocation     = mseloc
        , modifyScheduledEventDataName         = msename
        , modifyScheduledEventDataPrivacyLevel = msepl
        , modifyScheduledEventDataStartTime    = msest
        , modifyScheduledEventDataEndTime      = mseet
        , modifyScheduledEventDataDescription  = msedesc
        , modifyScheduledEventDataType         = msetype
        , modifyScheduledEventDataStatus       = msestat
        , modifyScheduledEventDataImage        = mseimg
        , modifyScheduledEventDataRecurrenceRule = mserr
        }
    )

-- | An User that subscribed to a Scheduled Event
data ScheduledEventUser = ScheduledEventUser
  { scheduledEventUserEvent       :: ScheduledEventId
  , scheduledEventUserUser        :: User
  , scheduledEventUserGuildMember :: Maybe GuildMember
  }

instance FromJSON ScheduledEventUser where
  parseJSON = withObject
    "ScheduledEventUser"
    (\v ->
      ScheduledEventUser
        <$> v .:  "guild_scheduled_event_id"
        <*> v .:  "user"
        <*> v .:? "member"
    )
