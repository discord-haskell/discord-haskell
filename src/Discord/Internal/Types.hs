-- | Re-export ALL the internal type modules. Hiding is in Discord.Types
module Discord.Internal.Types
  ( module Discord.Internal.Types.Prelude,
    module Discord.Internal.Types.ApplicationInfo,
    module Discord.Internal.Types.Channel,
    module Discord.Internal.Types.Color,
    module Discord.Internal.Types.Events,
    module Discord.Internal.Types.Gateway,
    module Discord.Internal.Types.Guild,
    module Discord.Internal.Types.User,
    module Discord.Internal.Types.Embed,
    module Discord.Internal.Types.Components,
    module Discord.Internal.Types.Emoji,
    module Discord.Internal.Types.RolePermissions,
    module Discord.Internal.Types.AutoModeration,
    module Discord.Internal.Types.AuditLog,
    module Data.Aeson,
    module Data.Time.Clock,
    userFacingEvent,
  )
where

import Data.Aeson (Object, ToJSON (toJSON))
import Data.Time.Clock (UTCTime (..))
import Discord.Internal.Types.ApplicationInfo
import Discord.Internal.Types.Channel
import Discord.Internal.Types.Color
import Discord.Internal.Types.Components
import Discord.Internal.Types.Embed
import Discord.Internal.Types.Emoji
import Discord.Internal.Types.Events
import Discord.Internal.Types.Gateway
import Discord.Internal.Types.Guild
import Discord.Internal.Types.Prelude
import Discord.Internal.Types.User
import Discord.Internal.Types.RolePermissions
import Discord.Internal.Types.AutoModeration
import Discord.Internal.Types.AuditLog hiding ( MkAuditLogEvent )

-- | Converts an internal event to its user facing counterpart
userFacingEvent :: EventInternalParse -> Event
userFacingEvent event = case event of
  InternalReady a b c d e f g -> Ready a b c d e f g
  InternalResumed a -> Resumed a
  InternalGatewayDisconnected -> GatewayDisconnected
  InternalAutoModerationRuleCreate a -> AutoModerationRuleCreate a
  InternalAutoModerationRuleUpdate a -> AutoModerationRuleUpdate a
  InternalAutoModerationRuleDelete a -> AutoModerationRuleDelete a
  InternalAutoModerationActionExecution a -> AutoModerationActionExecution a
  InternalApplicationCommandPermissionsUpdate a -> ApplicationCommandPermissionsUpdate a
  InternalChannelCreate a -> ChannelCreate a
  InternalChannelUpdate a -> ChannelUpdate a
  InternalChannelDelete a -> ChannelDelete a
  InternalThreadCreate a -> ThreadCreate a
  InternalThreadUpdate a -> ThreadUpdate a
  InternalThreadMemberUpdate a -> ThreadMemberUpdate a
  InternalThreadDelete a -> ThreadDelete a
  InternalThreadListSync a -> ThreadListSync a
  InternalThreadMembersUpdate a -> ThreadMembersUpdate a
  InternalChannelPinsUpdate a b -> ChannelPinsUpdate a b
  InternalGuildCreate a b -> GuildCreate a b
  InternalGuildUpdate a -> GuildUpdate a
  InternalGuildDelete a -> GuildDelete a
  InternalGuildBanAdd a b -> GuildBanAdd a b
  InternalGuildBanRemove a b -> GuildBanRemove a b
  InternalGuildEmojiUpdate a b -> GuildEmojiUpdate a b
  InternalGuildStickersUpdate a b -> GuildStickersUpdate a b
  InternalGuildIntegrationsUpdate a -> GuildIntegrationsUpdate a
  InternalGuildMemberAdd a b -> GuildMemberAdd a b
  InternalGuildMemberRemove a b -> GuildMemberRemove a b
  InternalGuildMemberUpdate a -> GuildMemberUpdate a
  InternalGuildMemberChunk a b -> GuildMemberChunk a b
  InternalGuildRoleCreate a b -> GuildRoleCreate a b
  InternalGuildRoleUpdate a b -> GuildRoleUpdate a b
  InternalGuildRoleDelete a b -> GuildRoleDelete a b
  InternalGuildScheduledEventCreate a -> GuildScheduledEventCreate a
  InternalGuildScheduledEventUpdate a -> GuildScheduledEventUpdate a
  InternalGuildScheduledEventDelete a -> GuildScheduledEventDelete a
  InternalGuildScheduledEventUserAdd a -> GuildScheduledEventUserAdd a
  InternalGuildScheduledEventUserRemove a -> GuildScheduledEventUserRemove a
  InternalMessageCreate a -> MessageCreate a
  InternalMessageUpdate a -> MessageUpdate a
  InternalMessageDelete a -> MessageDelete a
  InternalGuildAuditLogEntryCreate a b -> GuildAuditLogEntryCreate a b
  InternalMessageDeleteBulk a -> MessageDeleteBulk a
  InternalMessageReactionAdd a -> MessageReactionAdd a
  InternalMessageReactionRemove a -> MessageReactionRemove a
  InternalMessageReactionRemoveAll a -> MessageReactionRemoveAll a
  InternalMessageReactionRemoveEmoji a -> MessageReactionRemoveEmoji a
  InternalInviteCreate a -> InviteCreate a
  InternalInviteDelete a -> InviteDelete a
  InternalMessagePollVoteAdd a -> MessagePollVoteAdd a
  InternalMessagePollVoteRemove a -> MessagePollVoteRemove a
  InternalPresenceUpdate a -> PresenceUpdate a
  InternalTypingStart a -> TypingStart a
  InternalUserUpdate a -> UserUpdate a
  InternalWebhooksUpdate a b -> WebhooksUpdate a b
  InternalInteractionCreate a -> InteractionCreate a
  InternalUnknownEvent a b -> UnknownEvent a b
