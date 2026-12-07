import Lean

namespace Lip.WebDefaults
open Lean

private def on := Json.bool true
private def off := Json.bool false
private def str := Json.str
private def num (value : Int) : Json := toJson value
private def emptyList := Json.arr #[]
private def emptyObject := Json.mkObj []

private def permissionPolicy (group : String) (allowNobody : Bool := true)
    (allowEveryone : Bool := false) (requireRole : Bool := false)
    (systemDefault : Option String := none) (roles : List String := []) : Json :=
  Json.mkObj
    [("default_group_name", str group), ("allow_nobody_group", toJson allowNobody),
     ("allow_everyone_group", toJson allowEveryone), ("require_system_group", toJson requireRole),
     ("allow_internet_group", off), ("default_for_system_groups", toJson systemDefault),
     ("allowed_system_groups", toJson roles)]

private def realmPermissions : Json := Json.mkObj [
  ("create_multiuse_invite_group", permissionPolicy "role:administrators"),
  ("can_access_all_users_group", permissionPolicy "role:everyone" (allowNobody := false) (allowEveryone := true) (requireRole := true)
    (roles := ["role:everyone", "role:members"])),
  ("can_add_subscribers_group", permissionPolicy "role:members"),
  ("can_add_custom_emoji_group", permissionPolicy "role:members"),
  ("can_create_bots_group", permissionPolicy "role:members"),
  ("can_create_groups", permissionPolicy "role:members"),
  ("can_create_public_channel_group", permissionPolicy "role:members"),
  ("can_create_private_channel_group", permissionPolicy "role:members"),
  ("can_create_web_public_channel_group", permissionPolicy "role:owners" (requireRole := true)
    (roles := ["role:moderators", "role:administrators", "role:owners", "role:nobody"])),
  ("can_create_write_only_bots_group", permissionPolicy "role:members"),
  ("can_delete_any_message_group", permissionPolicy "role:administrators"),
  ("can_delete_own_message_group", permissionPolicy "role:everyone" (allowEveryone := true)),
  ("can_invite_users_group", permissionPolicy "role:members"),
  ("can_manage_all_groups", permissionPolicy "role:owners" (allowNobody := false)),
  ("can_manage_billing_group", permissionPolicy "role:administrators" (allowNobody := false)),
  ("can_mention_many_users_group", permissionPolicy "role:administrators" (allowEveryone := true)),
  ("can_move_messages_between_channels_group", permissionPolicy "role:members"),
  ("can_move_messages_between_topics_group", permissionPolicy "role:everyone" (allowEveryone := true)),
  ("can_resolve_topics_group", permissionPolicy "role:everyone" (allowEveryone := true)),
  ("can_set_delete_message_policy_group", permissionPolicy "role:moderators"),
  ("can_set_topics_policy_group", permissionPolicy "role:members" (allowEveryone := true)),
  ("can_summarize_topics_group", permissionPolicy "role:everyone" (allowEveryone := true)),
  ("direct_message_initiator_group", permissionPolicy "role:everyone" (allowEveryone := true)),
  ("direct_message_permission_group", permissionPolicy "role:everyone" (allowEveryone := true)),
  ("workplace_users_group", permissionPolicy "role:everyone" (allowEveryone := true))
]

private def streamPermissions : Json := Json.mkObj [
  ("can_add_subscribers_group", permissionPolicy "role:nobody"),
  ("can_administer_channel_group", permissionPolicy "channel_creator"),
  ("can_create_topic_group", permissionPolicy "role:everyone" (allowEveryone := true)),
  ("can_delete_any_message_group", permissionPolicy "role:nobody" (allowEveryone := true)),
  ("can_delete_own_message_group", permissionPolicy "role:nobody" (allowEveryone := true)),
  ("can_move_messages_out_of_channel_group", permissionPolicy "role:nobody" (allowEveryone := true)),
  ("can_move_messages_within_channel_group", permissionPolicy "role:nobody" (allowEveryone := true)),
  ("can_remove_subscribers_group", permissionPolicy "role:administrators" (allowEveryone := true)),
  ("can_send_message_group", permissionPolicy "role:everyone" (allowEveryone := true)),
  ("can_subscribe_group", permissionPolicy "role:nobody"),
  ("can_resolve_topics_group", permissionPolicy "role:nobody" (allowEveryone := true))
]

private def groupPermissions : Json := Json.mkObj [
  ("can_add_members_group", permissionPolicy "group_creator" (systemDefault := some "role:nobody")),
  ("can_join_group", permissionPolicy "role:nobody" (systemDefault := some "role:nobody")),
  ("can_leave_group", permissionPolicy "role:everyone" (allowEveryone := true) (systemDefault := some "role:nobody")),
  ("can_manage_group", permissionPolicy "group_creator" (systemDefault := some "role:nobody")),
  ("can_mention_group", permissionPolicy "role:everyone" (allowEveryone := true) (systemDefault := some "role:nobody")),
  ("can_remove_members_group", permissionPolicy "role:nobody" (systemDefault := some "role:nobody"))
]

/-- Realm configuration exposed to the Zulip 13.3 web application. -/
def realm : List (String × Json) := [
  ("custom_profile_fields", emptyList),
  ("custom_profile_field_types", Json.mkObj [
    ("SHORT_TEXT", Json.mkObj [
      ("id", num 1),
      ("name", str "Short text")
    ]),
    ("PARAGRAPH", Json.mkObj [
      ("id", num 2),
      ("name", str "Long text")
    ]),
    ("DATE", Json.mkObj [
      ("id", num 3),
      ("name", str "Date")
    ]),
    ("DROPDOWN", Json.mkObj [
      ("id", num 4),
      ("name", str "List of options")
    ]),
    ("URL", Json.mkObj [
      ("id", num 5),
      ("name", str "Link")
    ]),
    ("EXTERNAL_ACCOUNT", Json.mkObj [
      ("id", num 6),
      ("name", str "External account")
    ]),
    ("USER", Json.mkObj [
      ("id", num 7),
      ("name", str "User")
    ]),
    ("PRONOUNS", Json.mkObj [
      ("id", num 8),
      ("name", str "Pronouns")
    ])
  ]),
  ("giphy_api_key", str ""),
  ("gif_rating_policy_options", Json.mkObj [
    ("disabled", Json.mkObj [
      ("id", num 0),
      ("name", str "Disabled")
    ])
  ]),
  ("max_avatar_file_size_mib", num 5),
  ("max_channel_folder_description_length", num 1024),
  ("max_channel_folder_name_length", num 60),
  ("max_file_upload_size_mib", num 32),
  ("max_icon_file_size_mib", num 5),
  ("max_logo_file_size_mib", num 5),
  ("max_message_length", num 10000),
  ("max_reminder_note_length", num 1000),
  ("max_stream_description_length", num 1024),
  ("max_stream_name_length", num 60),
  ("max_topic_length", num 60),
  ("max_bulk_subscription_messages", num 100),
  ("password_min_guesses", num 10000),
  ("password_min_length", num 8),
  ("password_max_length", num 100),
  ("realm_allow_message_editing", on),
  ("realm_authentication_methods", Json.mkObj [
    ("Email", Json.mkObj [
      ("enabled", on),
      ("available", on)
    ])
  ]),
  ("realm_available_video_chat_providers", Json.mkObj [
    ("disabled", Json.mkObj [
      ("name", str "None"),
      ("id", num 0)
    ]),
    ("jitsi_meet", Json.mkObj [
      ("name", str "Jitsi Meet"),
      ("id", num 1)
    ])
  ]),
  ("realm_avatar_changes_disabled", off),
  ("realm_bot_domain", str ""),
  ("realm_can_access_all_users_group", num 3),
  ("realm_can_add_custom_emoji_group", num 2),
  ("realm_can_add_subscribers_group", num 4),
  ("realm_can_create_bots_group", num 2),
  ("realm_can_create_groups", num 2),
  ("realm_can_create_public_channel_group", num 4),
  ("realm_can_create_private_channel_group", num 4),
  ("realm_can_create_web_public_channel_group", num 2),
  ("realm_can_create_write_only_bots_group", num 2),
  ("realm_can_delete_any_message_group", num 7),
  ("realm_can_delete_own_message_group", num 3),
  ("realm_can_invite_users_group", num 2),
  ("realm_can_manage_all_groups", num 2),
  ("realm_can_manage_billing_group", num 2),
  ("realm_can_mention_many_users_group", num 4),
  ("realm_can_move_messages_between_channels_group", num 4),
  ("realm_can_move_messages_between_topics_group", num 4),
  ("realm_can_resolve_topics_group", num 4),
  ("realm_can_set_delete_message_policy_group", num 7),
  ("realm_can_set_topics_policy_group", num 7),
  ("realm_can_summarize_topics_group", num 2),
  ("realm_create_multiuse_invite_group", num 2),
  ("realm_date_created", num 0),
  ("realm_default_avatar_source", str "G"),
  ("realm_default_code_block_language", str ""),
  ("realm_default_external_accounts", emptyObject),
  ("realm_default_language", str "en"),
  ("realm_description", str ""),
  ("realm_digest_emails_enabled", off),
  ("realm_digest_weekday", num 1),
  ("realm_direct_message_initiator_group", num 3),
  ("realm_direct_message_permission_group", num 3),
  ("realm_disallow_disposable_email_addresses", on),
  ("realm_domains", emptyList),
  ("realm_email_auth_enabled", on),
  ("realm_email_changes_disabled", off),
  ("realm_emails_restricted_to_domains", off),
  ("realm_embedded_bots", emptyList),
  ("realm_empty_topic_display_name", str "general chat"),
  ("realm_enable_guest_user_dm_warning", on),
  ("realm_enable_guest_user_indicator", on),
  ("realm_enable_read_receipts", on),
  ("realm_enable_spectator_access", off),
  ("realm_gif_rating_policy", num 0),
  ("realm_icon_source", str "D"),
  ("realm_icon_url", str "/static/images/logo/zulip-icon-square.svg"),
  ("realm_incoming_webhook_bots", emptyList),
  ("realm_media_preview_size", num 150),
  ("realm_inline_image_preview", on),
  ("realm_inline_url_embed_preview", off),
  ("realm_invite_required", on),
  ("realm_jitsi_server_url", Json.null),
  ("realm_linkifiers", emptyList),
  ("realm_logo_source", str "D"),
  ("realm_logo_url", str "/static/images/logo/zulip-org-logo.svg"),
  ("realm_message_content_allowed_in_email_notifications", on),
  ("realm_message_content_edit_limit_seconds", Json.null),
  ("realm_message_content_delete_limit_seconds", Json.null),
  ("realm_message_edit_history_visibility_policy", str "all"),
  ("realm_message_retention_days", num (-1)),
  ("realm_moderation_request_channel_id", num (-1)),
  ("realm_move_messages_between_streams_limit_seconds", Json.null),
  ("realm_move_messages_within_stream_limit_seconds", Json.null),
  ("realm_name_changes_disabled", off),
  ("realm_new_stream_announcements_stream_id", num (-1)),
  ("realm_night_logo_source", str "D"),
  ("realm_night_logo_url", str "/static/images/logo/zulip-org-logo.svg"),
  ("realm_org_type", num 0),
  ("realm_owner_full_content_access", off),
  ("realm_password_auth_enabled", on),
  ("realm_plan_type", num 1),
  ("realm_playgrounds", emptyList),
  ("realm_presence_disabled", off),
  ("realm_push_notifications_enabled", off),
  ("realm_push_notifications_enabled_end_timestamp", Json.null),
  ("realm_require_e2ee_push_notifications", off),
  ("realm_require_unique_names", off),
  ("realm_send_channel_events_messages", off),
  ("realm_send_welcome_emails", off),
  ("realm_signup_announcements_stream_id", num (-1)),
  ("realm_topics_policy", str "allow_empty_topic"),
  ("realm_upload_quota_mib", Json.null),
  ("realm_video_chat_provider", num 0),
  ("realm_waiting_period_threshold", num 0),
  ("realm_want_advertise_in_communities_directory", off),
  ("realm_welcome_message_custom_text", str ""),
  ("realm_workplace_users_group", num 2),
  ("realm_zulip_update_announcements_stream_id", num (-1)),
  ("server_avatar_changes_disabled", off),
  ("server_can_summarize_topics", off),
  ("server_emoji_data_url", str "/static/generated/emoji/emoji_api.json"),
  ("server_google_meet_app_internal", off),
  ("server_inline_image_preview", on),
  ("server_inline_url_embed_preview", off),
  ("server_max_deactivated_realm_deletion_days", Json.null),
  ("server_min_deactivated_realm_deletion_days", Json.null),
  ("server_jitsi_server_url", Json.null),
  ("server_name_changes_disabled", off),
  ("server_needs_upgrade", off),
  ("server_presence_offline_threshold_seconds", num 200),
  ("server_presence_ping_interval_seconds", num 60),
  ("server_report_message_types", emptyList),
  ("server_supported_permission_settings", Json.mkObj [
    ("realm", realmPermissions),
    ("stream", streamPermissions),
    ("group", groupPermissions)
  ]),
  ("server_thumbnail_formats", emptyList),
  ("server_typing_started_expiry_period_milliseconds", num 45000),
  ("server_typing_started_wait_period_milliseconds", num 30000),
  ("server_typing_stopped_wait_period_milliseconds", num 12000),
  ("server_web_public_streams_enabled", off),
  ("settings_send_digest_emails", off),
  ("stop_words", emptyList),
  ("tenor_api_key", str ""),
  ("klipy_api_key", str ""),
  ("upgrade_text_for_wide_organization_logo", str ""),
  ("zulip_feature_level", num 517),
  ("zulip_merge_base", str "13.3"),
  ("zulip_plan_is_not_limited", on),
  ("zulip_version", str "13.3")
]

/-- Initial user preferences. The current user's persisted settings can override these. -/
def userPreferences : List (String × Json) := [
  ("enable_stream_audible_notifications", off),
  ("enable_stream_desktop_notifications", off),
  ("enable_stream_email_notifications", off),
  ("enable_stream_push_notifications", off),
  ("wildcard_mentions_notify", on),
  ("enable_desktop_notifications", off),
  ("enable_offline_email_notifications", off),
  ("enable_offline_push_notifications", off),
  ("enable_sounds", on),
  ("enable_followed_topic_audible_notifications", on),
  ("enable_followed_topic_desktop_notifications", on),
  ("enable_followed_topic_email_notifications", off),
  ("enable_followed_topic_push_notifications", off),
  ("enable_followed_topic_wildcard_mentions_notify", on),
  ("allow_private_data_export", off),
  ("automatically_follow_topics_policy", num 3),
  ("automatically_follow_topics_where_mentioned", on),
  ("automatically_unmute_topics_in_muted_streams_policy", num 2),
  ("available_notification_sounds", Json.arr #[
    str "none",
    str "ascend",
    str "beep_boop",
    str "bink",
    str "bright",
    str "brlip",
    str "chime",
    str "deep tom",
    str "ding",
    str "double tap",
    str "down",
    str "dry bongos",
    str "dutdut",
    str "fast ascend",
    str "flute",
    str "friendly",
    str "kick roll",
    str "loud tintong",
    str "metallic snare",
    str "pan",
    str "shaker",
    str "simple",
    str "stairs",
    str "subtle",
    str "swish",
    str "tintong",
    str "up",
    str "wood block",
    str "zaping",
    str "zing",
    str "zulip"
  ]),
  ("color_scheme", num 1),
  ("default_language", str "en"),
  ("demote_inactive_streams", num 1),
  ("desktop_icon_count_display", num 1),
  ("display_emoji_reaction_users", on),
  ("email_address_visibility", num 1),
  ("email_notifications_batching_period_seconds", num 120),
  ("emojiset", str "google"),
  ("emojiset_choices", Json.arr #[
    Json.mkObj [
      ("key", str "google"),
      ("text", str "Google")
    ],
    Json.mkObj [
      ("key", str "twitter"),
      ("text", str "Twitter")
    ],
    Json.mkObj [
      ("key", str "text"),
      ("text", str "Plain text")
    ]
  ]),
  ("enable_digest_emails", off),
  ("enable_drafts_synchronization", on),
  ("enable_login_emails", off),
  ("enable_marketing_emails", off),
  ("enable_online_push_notifications", off),
  ("enter_sends", off),
  ("fluid_layout_width", off),
  ("hide_ai_features", off),
  ("high_contrast_mode", off),
  ("left_side_userlist", off),
  ("message_content_in_email_notifications", on),
  ("notification_sound", str "zulip"),
  ("pm_content_in_desktop_notifications", on),
  ("presence_enabled", on),
  ("realm_name_in_email_notifications_policy", num 1),
  ("receives_typing_notifications", on),
  ("resolved_topic_notice_auto_read_policy", str "except_followed"),
  ("send_private_typing_notifications", on),
  ("send_read_receipts", on),
  ("send_stream_typing_notifications", on),
  ("starred_message_counts", on),
  ("timezone", str "UTC"),
  ("translate_emoticons", off),
  ("twenty_four_hour_time", off),
  ("user_list_style", num 3),
  ("web_animate_image_previews", str "on_hover"),
  ("web_channel_default_view", num 1),
  ("web_escape_navigates_to_home_view", on),
  ("web_font_size_px", num 16),
  ("web_home_view", str "inbox"),
  ("web_inbox_show_channel_folders", on),
  ("web_left_sidebar_show_channel_folders", on),
  ("web_left_sidebar_unreads_count_summary", on),
  ("web_line_height_percent", num 140),
  ("web_mark_read_on_scroll_policy", num 1),
  ("web_navigate_to_sent_message", on),
  ("web_stream_unreads_count_display_policy", num 2),
  ("web_suggest_update_timezone", on)
]

def userSettings : Json := Json.mkObj userPreferences

def realmUserSettings : Json := Json.mkObj
  (userPreferences.filter fun (key, _) => !["timezone", "web_suggest_update_timezone"].contains key)

/-- Static registration data for features with no current records. -/
def register : List (String × Json) := [
  ("alert_words", emptyList),
  ("realm_emoji", emptyObject),
  ("realm_billing", Json.mkObj [
    ("has_pending_sponsorship_request", off)
  ]),
  ("realm_bots", emptyList),
  ("cross_realm_bots", emptyList),
  ("saved_snippets", emptyList),
  ("channel_folders", emptyList),
  ("scheduled_messages", emptyList),
  ("reminders", emptyList),
  ("onboarding_steps", emptyList),
  ("navigation_tour_video_url", Json.null),
  ("navigation_views", emptyList)
]

end Lip.WebDefaults
