import Forms.Types
import Lean.Data.Json
import LipWeb.Api
import LipWeb.Model

namespace LipWeb

open Lean Web

inductive Msg where
  | noop
  -- Lifecycle & Event Loop
  | bootstrapDone (result : Except Api.ApiFailure BootstrapData) (initialHash : String) (tzOffsetMinutes : Int)
  | reRegisterDone (result : Except Api.ApiFailure BootstrapData)
  | pollDone (result : Except Api.ApiFailure (Array Json))
  | pollRetryTick
  | presenceTick
  | presenceDone (result : Except Api.ApiFailure Json)
  | hashChanged (rawHash : String)
  | dismissBanner
  -- Navigation & Shell
  | selectRail (tab : RailTab)
  | navigate (route : ViewRoute)
  | toggleMobileSidebar
  | toggleMobileSearch
  | toggleRightSidebar
  | toggleAccountMenu (anchor : AccountMenuAnchor)
  | toggleGearMenu
  | closePopovers
  -- Filters & Search
  | sidebarFilterInput (input : Forms.Input)
  | dmFilterInput (input : Forms.Input)
  | searchInput (input : Forms.Input)
  | submitSearch
  | clearSearch
  -- Feed loading & pagination
  | feedLoaded (queueEpoch historyRequestGen : Nat) (route : ViewRoute) (result : Except Api.ApiFailure MessagesResponse)
  | loadOlderFeed
  | loadNewerHistory
  | dmPreviewsLoaded (queueEpoch previewGen : Nat) (remaining : List Nat) (result : Except Api.ApiFailure MessagesResponse)
  | savedMessagesLoaded (queueEpoch savedGen : Nat) (batch : Array Nat) (result : Except Api.ApiFailure MessagesResponse)
  -- Main Composer
  | composerInput (input : Forms.Input)
  | composerFormat (kind : String)
  | toggleMentionPicker (target : String)
  | toggleEmojiInsert (target : String)
  | insertMention (target : String) (user : UserProfile)
  | insertEmoji (target : String) (emojiName : String)
  | toggleComposerPreview
  | previewRendered (route : ViewRoute) (result : Except Api.ApiFailure String)
  | triggerUpload (target : String)
  | composerFilesInput (input : Forms.Input)
  | threadFilesInput (input : Forms.Input)
  | uploadDone (target : ComposerSubmission) (result : Except Api.ApiFailure String)
      (files : List Forms.File)
  | sendMainMessage
  | mainMessageSent (submitted : ComposerSubmission) (result : Except Api.ApiFailure Nat)
  | saveCurrentDraft
  | draftSaved (submitted : ComposerSubmission) (result : Except Api.ApiFailure Unit)
  -- New Message "To:" Screen
  | openNewMessage
  | closeNewMessage
  | newMessageInput (input : Forms.Input)
  | pickFirstNewMessageSuggestion
  | pickNewMessageChannel (streamId : Nat)
  | addNewMessageRecipient (userId : Nat)
  | removeNewMessageRecipient (userId : Nat)
  -- Thread Panel & Starting Threads
  | replyInThread (msgId : Nat)
  | channelTopicsForThread (msgId streamId : Nat) (result : Except Api.ApiFailure (Array String))
  | threadStarted (queueEpoch fallbackStreamId : Nat) (topic : String) (msgId : Nat)
      (result : Except Api.ApiFailure (Nat × Option Nat))
  | openThread (streamId : Nat) (topic : String) (rootId : Option Nat)
  | closeThread
  | threadLoaded (panelId historyRequestGen : Nat) (prepend : Bool) (result : Except Api.ApiFailure MessagesResponse)
  | threadRootLoaded (panelId historyRequestGen : Nat) (result : Except Api.ApiFailure MessagesResponse)
  | loadEarlierThread
  | threadComposerInput (input : Forms.Input)
  | threadComposerFormat (kind : String)
  | toggleAlsoSendToChannel
  | sendThreadReply
  | threadReplySent (submitted : ComposerSubmission) (alsoChannel : Bool) (result : Except Api.ApiFailure Nat)
  -- Message Actions (Main Feed & Thread)
  | toggleActionMenu (msgId : Nat) (inThread : Bool)
  | toggleReaction (msgId : Nat) (emojiName emojiCode reactionType : String)
  | toggleStar (msgId : Nat)
  | openEmojiPicker (msgId : Nat) (inThread : Bool)
  | startEditMessage (msgId : Nat) (inThread : Bool) (readOnly : Bool)
  | rawMessageLoaded (msgId : Nat) (inThread : Bool) (readOnly : Bool) (result : Except Api.ApiFailure String)
  | mainEditInput (input : Forms.Input)
  | threadEditInput (input : Forms.Input)
  | saveEditMessage (inThread : Bool)
  | cancelEditMessage (inThread : Bool)
  | quoteMessage (msgId : Nat) (inThread : Bool)
  | forwardMessage (msgId : Nat)
  | markUnreadFrom (msgId : Nat) (inThread : Bool)
  | copyMessageLink (msgId : Nat)
  | copiedFeedback (ok : Bool)
  | openMoveModal (msgId : Nat)
  | moveModalStream (streamId : Nat)
  | moveModalTopic (input : Forms.Input)
  | moveModalPropagate (mode : String)
  | submitMoveMessage
  | openDeleteConfirm (msgId : Nat)
  | confirmDeleteMessage (msgId : Nat)
  | openReadReceipts (msgId : Nat)
  | readReceiptsLoaded (msgId : Nat) (result : Except Api.ApiFailure (Array Nat))
  | openReminderModal (msgId : Nat)
  | reminderDelay (minutes : Nat)
  | submitReminder
  | deleteReminder (remId : Nat)
  -- Scheduled Messages & Drafts
  | openScheduleModal (inThread : Bool)
  | scheduleDelay (minutes : Nat)
  | submitScheduledMessage
  | messageScheduled (submitted : ComposerSubmission) (delayMinutes : Nat) (result : Except Api.ApiFailure Unit)
  | restoreDraft (draft : Draft)
  | deleteDraft (draftId : Nat)
  | deleteScheduled (schedId : Nat)
  -- Channels
  | openCreateChannelModal
  | createChannelName (input : Forms.Input)
  | createChannelDesc (input : Forms.Input)
  | toggleCreateChannelPrivate
  | submitCreateChannel
  | openChannelSettings (streamId : Nat)
  | channelSettingsName (input : Forms.Input)
  | channelSettingsDesc (input : Forms.Input)
  | toggleChannelSettingsMuted
  | submitChannelSettings
  | joinChannel (name : String)
  | leaveChannel (name : String)
  -- Settings & Auth
  | setColorScheme (scheme : Nat)
  | toggleEnterSends
  | settingsFullNameInput (input : Forms.Input)
  | settingsStatusInput (input : Forms.Input)
  | settingsOldPwInput (input : Forms.Input)
  | settingsNewPwInput (input : Forms.Input)
  | saveProfileSettings
  | saveUserStatus
  | submitChangePassword
  | settingsSaved (message : String) (result : Except Api.ApiFailure Unit)
  | openHelpModal
  | closeModal
  | copySelfEmail
  | startGoogleAuth (returnPath : String) (loginHint : Option String)
  | linkGoogleAccount
  | googleLinkStarted (result : Except Api.ApiFailure String)
  | revokeGoogleGrant
  | googleGrantRevoked (result : Except Api.ApiFailure Unit)
  | oauthStatusLoaded (result : Except Api.ApiFailure OAuthStatus)
  | signOut
  | signOutDone (result : Except Api.ApiFailure Unit)
  -- Generic action completion
  | apiDone (successBanner : Option String) (result : Except Api.ApiFailure Unit)

end LipWeb
