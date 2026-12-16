<p>
  <a href="https://melpa.org/#/slack"><img alt="MELPA" src="https://melpa.org/packages/slack-badge.svg"/></a>
</p>
<p align="center"><img src="https://raw.githubusercontent.com/yuya373/emacs-slack/assets/assets/slack-logo.svg?sanitize=true" width=300 height=126/></p>
<p align="center"><b>Emacs Slack</b></p>
<p align="center">GNU Emacs client for <a href="https://slack.com/">Slack</a>.</p>

---

## Preview

You can see some gifs on the [wiki](https://github.com/emacs-slack/emacs-slack/wiki/ScreenShots).

## Configuration

[How to get token and cookie](#how-to-get-token-and-cookie)

If your token expires, you can use `slack-refresh-token` for a way to refresh interactively.

```elisp
(use-package slack
  :bind (("C-c S K" . slack-stop)
         ("C-c S c" . slack-select-rooms)
         ("C-c S u" . slack-select-unread-rooms)
         ("C-c S U" . slack-user-select)
         ("C-c S s" . slack-search-from-messages)
         ("C-c S J" . slack-jump-to-browser)
         ("C-c S j" . slack-jump-to-app)
         ("C-c S e" . slack-insert-emoji)
         ("C-c S E" . slack-message-edit)
         ("C-c S r" . slack-message-add-reaction)
         ("C-c S t" . slack-thread-show-or-create)
         ("C-c S g" . slack-message-redisplay)
         ("C-c S G" . slack-conversations-list-update-quick)
         ("C-c S q" . slack-quote-and-reply)
         ("C-c S Q" . slack-quote-and-reply-with-link)
         (:map slack-thread-message-buffer-mode-map
               (("C-c '" . slack-message-write-another-buffer)))
         (:map slack-message-buffer-mode-map
               (("C-c '" . slack-message-write-another-buffer)))
         (:map slack-message-compose-buffer-mode-map
               (("C-c '" . slack-message-send-from-buffer)))
         )
  :custom
  (slack-extra-subscribed-channels (mapcar 'intern (list "some-channel")))
  (slack-activity-feed-watch-channels '("announcements" "C1234567890"))
  :config
  (slack-register-team
     :name "clojurians"
     :token "xoxc-sssssssssss-88888888888-hhhhhhhhhhh-jjjjjjjjjj"
     :cookie "xoxd-sssssssssss-88888888888-hhhhhhhhhhh-jjjjjjjjjj"
     :full-and-display-names t
     :default t
     :subscribed-channels nil ;; using slack-extra-subscribed-channels because I can change it dynamically
     ))

(use-package alert
  :commands (alert)
  :init
  (setq alert-default-style 'notifier))

```

Note: this mode defaults on marking a conversation as read when its buffer is
shown in a window, and marking new messages as they arrive while it is visible.
Conversations whose buffers are hidden stay unread.
This will affects other clients if the mode is running, for example:
1. emacs-slack is running
2. mobile slack is running
3. message arrives in a conversation you have on screen in Emacs
4. emacs-slack marks it read
5. mobile slack never shows it

If you want to see the message as unread in mobile, set this property on the team:

```
(slack-register-team
     :name "clojurians"
     ...
     :mark-as-read-immediately nil
     )
```
That will make the message read only when cursor hovered on the message.

## How to get token and cookie

The easiest way is the interactive command `slack-refresh-token`: it
extracts the token and the cookies (`d`, `dbd`, `d-s` and `lc`) from a
locally installed, signed-in Slack desktop app (or Chrome) and applies
them to your team. It falls back to instructions for manual extraction
when no local client store is usable. On Linux, both standard
(`~/.config`) and snap installation locations are searched. The
extracted `d-s` and `lc` cookies matter for a device-bound Chrome
session: without them on the websocket handshake the connection
accepts but room buffers receive no events.

For `xoxc` tokens the registered cookie carries the `d` value, like
`xoxd-xxxx`. The value is sent as-is in the `Cookie` header prefixed
with `d=`, so further `name=value` pairs separated by `; ` (for
example a `dbd` cookie for a device-bound Chrome session) pass
through unchanged.  If your organization still requires the older
`d-s` or `lc` cookies, take them the same way and add them as
`name=value` pairs.

On Linux the extractor reads the safe-storage secret from the keyring
with `secret-tool` (or `kwallet-cli` on KDE); when no keyring service
is reachable it falls back to Chromium's well-known default password,
which only works if the browser was also started without keyring
access. It additionally needs `sqlite3` and `openssl` on the `PATH`.

For further explanation, see the documentation for the emojme project:
[(github.com/jackellenberger/emojme)](https://github.com/jackellenberger/emojme#slack-for-web)

Note that it is only possible to obtain the cookie manually, not through
client-side javascript, due to it being set as `HttpOnly` and `Secure`. See
[OWASP HttpOnly](https://owasp.org/www-community/HttpOnly#Browsers_Supporting_HttpOnly).

## How to secure your token

If someone steals your token they can use the token to impersonate
you, reading and posting to Slack as if they were you.  It's important
to take reasonable precautions to secure your token.

One way to do this is by using the Emacs `auth-source` library. Read
the [auth-source
documentation](https://www.gnu.org/software/emacs/manual/html_node/auth/index.html)
to learn how to use it to store login information for remote services.

Then configure the `auth-sources` variable to select a "backend"
store. The default backend is `~/.authinfo` file, which is simple but
also un-encrypted. A more complex option is to encrypt that
`.~/authinfo` file with `gnupg` and configure `auth-sources` to use
`~/.authinfo.gpg` as the source for all passwords and secrets. Other
backends exist beyond these; read the documentation for details.

How to store your slack tokens in your `auth-source` backend will vary
depending which backend you chose. See documentation for details. The
"host" and "user" fields can be whatever you like as long as they are
unique; as a suggestion use "myslackteam.slack.com" for host, and use
your email address for user. The "secret" or "password" field should
contain the token you obtained earlier ([How to get
token and cookie](#how-to-get-token-and-cookie)).

Do the same for the cookie, however for the "user" field append `^cookie`, so if
for the token you picked `user@email.com` then for the cookie use
`user@email.com^cookie`.

Then finally, in your Emacs init read the token from your
`auth-source`:

``` elisp
(slack-register-team
 :name "myslackteam"
 :token (auth-source-pick-first-password
         :host "myslackteam.slack.com"
         :user "me@example.com")
 :subscribed-channels '((channel1 channel2)))
```

If your token starts with `xoxc` you'll also need to manually obtain the cookie
as described in [How to get token and cookie](#how-to-get-token-and-cookie) and
make sure the "user" has `^cookie` in it as described above in [How to secure
your token](#how-to-secure-your-token):

``` elisp
(slack-register-team
 :name "myslackteam"
 :token (auth-source-pick-first-password
         :host "myslackteam.slack.com"
         :user "me@example.com")
 :cookie (auth-source-pick-first-password
         :host "myslackteam.slack.com"
         :user "me@example.com^cookie")
 :subscribed-channels '((channel1 channel2)))
```

If you do not specify `:cookie` then you'll automatically be prompted for one if
you are using an `xoxc` token.

For Enterprise Grid workspaces, `slack-register-team` also accepts
`:enterprise-token`. When both `:token` and `:enterprise-token` are configured,
emacs-slack chooses the token per Slack API endpoint and retries once with the
other token if Slack reports that the selected token is invalid or restricted
for that endpoint.

## How to use

I recommend to chat with slackbot for tutorial using `slack-im-select`.

### Loading request-backed views

Once a stable Slack target is known, emacs-slack displays its buffer before
starting the network request. Cached contents remain visible during refresh;
cold buffers show an explicit loading row, then update in place. This applies to
rooms and existing threads (including deep links), Activity Feed, saved items,
channel bookmarks, file lists and file details, message and file searches, All
threads, scheduled messages, pinned items, and remote dialogs. Primary results
appear before supplemental user or message hydration finishes. Failures are
shown in the same buffer with a retry action, duplicate opens share one request,
stale replies cannot replace newer state, and late replies do not recreate a
killed buffer. Malformed successful responses enter the same retryable failure
state instead of leaving the buffer stuck loading. First-page and load-more
pagination state is retained across buffer recreation.

Direct and multi-person conversations still resolve their stable room id first
when necessary. Member selection likewise waits until the target user is known;
local compose, edit, share, log, and new-thread buffers do not make an initial
page request.

Some terminology in the `slack-` functions:
- `im`: An IM (instant message) is a direct message between you and exactly one other Slack user.
- `channel`: A channel is a Slack channel which you are a member of
- `group`. Any chat (direct message or channel) which isn't an IM is a group.

- `slack-register-team`
  - set team configuration and create team.
  - :name and :token are required
- `slack-change-current-team`
  - change `slack-current-team` var
- `slack-start`
  - do authorize and initialize
- `slack-ws-close`
  - turn off websocket connection
- `slack-group-select`
  - select group from list
- `slack-im-select`
  - select direct message from list
- `slack-channel-select`
  - select channel from list
  - display the channel buffer immediately from cached history while current
    history and supplemental user data load in the background
  - an empty channel shows `(no messages)` after loading finishes
  - repeated `(load more)` requests are coalesced, and a late page cannot
    overwrite a newer channel refresh or pagination cursor
- `slack-group-list-update`
  - update group list
- `slack-im-list-update`
  - update direct message list
- `slack-channel-list-update`
  - update channel list
- `slack-show-channel-bookmarks`
  - display the channel-scoped bookmarks buffer immediately, retain cached
    bookmarks during refresh, and show a retry control on failure
- `slack-activity-feed-show`
  - show the activity feed
  - if the Activity feed buffer is already visible, showing or refreshing it
    updates that buffer instead of opening the same feed in another window
  - when cached data is available, display it immediately and refresh the
    cache in the background; if that refresh returns newer rows, the visible
    feed is redrawn from the fresh snapshot
  - set `slack-activity-feed-watch-channels` to include recent messages from
    specific channels in the feed, even when Slack would not otherwise show
    those messages as activity
  - watched-channel messages newer than the channel's last-read marker also
    contribute to the unread Activity indicator
  - unread-only Activity feeds show only unread watched-channel messages
  - incoming messages in watched channels update that unread indicator without
    waiting for the next Activity feed refresh
  - distinct Slack Activity entries for the same message, such as a mention
    and a reaction, are kept as separate feed rows
  - large Activity feeds keep their newest rows while asynchronous rendering
    finishes, including when an existing Activity feed buffer is refreshed
  - killing the Activity feed buffer mid-render stops the render instead of
    resurrecting the buffer with duplicated rows
  - missing Activity feed messages are fetched asynchronously and replace
    loading placeholders in place without redisplaying or reordering the buffer
  - Activity feed pagination reconciles visible rows with durable state, so
    stale pagination cannot overwrite or duplicate a newer background refresh
    and missing-message results survive buffer closure or mode changes;
    insertion errors remain distinct from request failures after a page commits
    and never leave subsequent `(load more)` attempts locked
  - opening a watched-channel Activity feed entry marks that channel read and
    clears the local Activity unread state and bullet for the entry after
    Slack confirms the mark, from anywhere in the entry's message body
  - opening an already-read watched-channel entry never moves the channel's
    server-side read cursor backward (which would mark newer messages unread
    in every Slack client)
  - press <kbd>t</kbd> on an Activity feed thread entry to open the associated
    thread
  - <kbd>RET</kbd> on a reaction or mention of a thread reply opens the reply in
    its thread, even though Slack's Activity payload omits the thread, and
    such replies load in the feed instead of showing as unavailable
  - press <kbd>u</kbd> (`slack-thread-toggle-subscription`) on any message in
    the Activity feed, a channel, or another message view to follow or
    unfollow its thread; the command no longer requires a thread buffer
  - opening a thread entry whose parent message is already loaded in the
    channel opens the thread correctly even when the cached parent lacks
    thread data
  - read Activity feed entries stay read in the local cache, so closing and
    reopening the feed does not bring back cleared unread dots
  - event-driven background refreshes update cached data without silently
    redrawing the visible Activity feed
  - event-driven cache refreshes are debounced with
    `slack-activity-refresh-debounce`, so busy workspaces no longer trigger
    several Activity API calls per second
  - Activity unread-summary refreshes also merge unread Activity rows into
    existing cached feed data, so opening the feed is less likely to show stale
    cached results after new notifications arrive
  - background unread-summary refreshes and event-driven cache refreshes store
    their snapshots under the feed mode they fetched, so the all-mode feed no
    longer loses read items (or its pagination cursor) every refresh cycle
  - one failing or unconnected team no longer freezes the modeline Activity
    unread summary for every team
  - thread subscribe/unsubscribe events that cannot be applied (the parent
    message is not cached locally) are logged instead of vanishing, making
    notification drift diagnosable
  - the startup conversations sync completes once instead of four times, so
    "Slack is ready!" appears once and the users.info burst is not repeated
    per conversation type
  - the interactive private-channel refresh also stores modern
    (C-prefixed) private channels instead of silently dropping them
  - `slack-load-more-message` keeps point on the message it was on
    (instead of jumping to a stale offset) and does nothing in a fully
    loaded channel instead of stacking duplicate "(no more messages)"
    lines
  - re-opening a thread that was missing middle replies splices them
    in chronologically instead of appending them after newer messages
  - assorted interactive-command guards: marking read off a message,
    first/last-message navigation in empty buffers, and copying a
    message link outside a Slack buffer report cleanly instead of
    signaling; thread buffers are keyed per channel so same-second
    threads in different channels cannot collide
  - cancelling a compose also closes its attachment-preview buffer;
    cancel/abort and dialog-submit window handling no longer signal in
    sole-window or undisplayed-buffer layouts; dialog external-select
    prompts show and enforce the minimum query length; the save-for-
    later prompt rejects empty input instead of scheduling "Next week"
  - the visible Activity feed is refreshed when the feed is shown or when
    <kbd>g</kbd> is pressed
  - Activity feed redraws preserve point on the current entry
  - selecting the already-selected Slack window does not emit false cursor
    leave and enter events or rescan its message images
  - image animation scans stay within the current message, including in
    Activity feeds, and skip unchanged image-property spans
  - `slack-activity-feed-watch-channel-limit` controls how many recent
    messages are fetched from each watched channel
  - entries can be channel names without `#` or channel IDs such as
    `C1234567890`; private channel names resolve too, and unresolved
    entries are logged
  - your own messages no longer flag rooms unread, bump the Activity
    unread count, or light the subscribed-threads indicator; the
    threads indicator only lights for threads you are subscribed to;
    @-name matching treats names as literal text (a name with a dot no
    longer false-positives)
- `slack-activity-feed-show-all`
  - show the Activity feed of every connected workspace in one buffer,
    newest first, with entries from all workspaces interleaved by time and
    each header prefixed with its workspace name
  - commands on an entry, such as opening it or marking it read, act in that
    entry's own workspace; <kbd>g</kbd> and <kbd>u</kbd> reload every
    workspace
  - each workspace is paginated separately, so entries older than the point
    every workspace with more pages has reached stay hidden until loading
    more reveals them in order
  - a workspace whose Activity fails to load is named at the top of the
    buffer while the others still display
- `slack-saved-items`
  - show saved messages and cache message data returned by Slack so the buffer
    can render newly fetched saved items immediately
  - displays a stable buffer before Slack returns the saved index, keeps rows
    visible while message content loads, and refreshes or retries in place
  - opening, refreshing, and paginating saved history do not mark its old
    messages, files, or unavailable-message placeholders as new activity
  - live save/unsave events remain visible when they arrive during refresh or
    pagination, including the first load before a saved-item cache exists, and
    removals stay scoped to the matching conversation; missing saved-item
    authors are fetched before hydration ends
  - optimistic save/unsave actions remain authoritative while their API write
    is pending and, through a bounded mutation journal, after acknowledgement
    for older message-producing reads; a stale room-history or saved-list
    message cannot overwrite that saved marker, and a rejected write restores
    and redraws the same live Saved Items buffer instead of leaving a phantom
    addition or removal; journal pruning preserves event order, so a newer
    live save/unsave event still overrides an older pending API write
  - selecting a team that has not connected yet starts it before saved items
    are fetched, instead of opening an empty buffer
  - saved files render as entries (previously every file-type saved item was
    silently invisible)
  - Saved Items redraws preserve point on the current entry, including when a
    refresh completes while opening that item
  - press <kbd>RET</kbd> on a saved item's thread-status link ("N replies, Last
    reply ...") to open the associated thread
  - to-dos are labelled `[to-do]`; press <kbd>f</kbd> to cycle between all
    items, to-dos only and saved items only
- `slack-todos` (<kbd>n t</kbd> in `slack-menu`)
  - opens the saved items buffer filtered to to-dos
- `slack-message-toggle-todo` (<kbd>T</kbd> on a message, <kbd>m t</kbd> in
  `slack-menu`)
  - adds the message at point to Slack's To-dos, whether or not it was saved;
    on a to-do, completes it, as Slack's checkbox does, so the message is no
    longer a to-do or a saved item
  - Slack's "Later" became separate Saved and To-dos sections in October 2026;
    both are saved items, told apart by their `todo_state`
  - the message action menu offers "Add to to-dos" or "Complete to-do", and
    "Add to-do with reminder" sets a due time
  - `slack-message-toggle-save` (<kbd>s</kbd>) removes the whole saved item,
    so on a to-do it asks before deleting the to-do; the action menu labels
    that removal "Remove from to-dos"
- `slack-room-pins-list`
  - press <kbd>RET</kbd> on a pinned message's thread-status link ("N replies,
    Last reply ...") to open the associated thread
- `slack-search-from-messages`
  - press <kbd>RET</kbd> on a search result's thread-status link ("N replies,
    Last reply ...") to open the associated thread
- `slack-message-embed-mention`
  - use to mention to user; bound to `@` in message, thread and edit buffers
- `slack-message-embed-channel`
  - use to mention to channel; bound to `#` in message, thread and edit buffers
  - `@` / `#` open the picker only at the start of a word; inside a word
    (`c#`, an email address), with `C-u`, or when the list is quit with
    `C-g` they insert the character. Buffers using `company-slack-backend`
    keep typing them literally. Set `slack-message-embed-on-typing` to nil
    to always type them literally.
- `slack-message-edit`
  - opens an edit buffer for the message at point, including messages shown in
    thread buffers
  - the edit is sent even when the original message has dropped out of the
    local message cache
- Compose, edit, and share buffers (<kbd>C-c C-c</kbd> to send)
  - attachments can be sent without any message text
  - the buffer closes only after Slack confirms the send; if the send fails
    (network error, archived channel, rejected message), the buffer stays
    open with your text intact and the error is shown in the echo area
- Message formatting on send
  - emoji shortcodes, links, inline code, and mentions inside `*bold*`,
    `_italic_`, and `~strike~` spans encode correctly instead of
    duplicating the span text or sending the mention as literal
    `<@USERID>` text
  - only `:shortcodes:` naming a known emoji (standard or team custom)
    are sent as emoji, so times like `12:30:45` stay plain text, and
    `:+1:` is now recognized
- Quoted Slack messages
  - quoted content appears once; formatted blocks take precedence over the
    plain-text version unless block formatting is disabled
  - press <kbd>RET</kbd> on a quoted/shared message to open the original
    message in emacs-slack
  - quoted-message permalinks can open messages from public channels, private
    channels, and direct messages
  - permalinks to plain (non-threaded) messages open the channel directly
    instead of being routed through the thread path, which could leave the
    message displaying a spurious "0 replies" thread line
  - room deep links use the team's current room object, so replacing the
    conversation cache while a link is opening cannot strand its navigation on
    obsolete loading state
  - if emacs-slack has not loaded the target team or channel, the permalink
    opens in the default browser instead of raising an error
- `slack-emoji-dwim`
  - select an emoji and use it where the cursor is: as a reaction to the
    message at point, or inserted in the text you are typing
- `slack-file-upload`
  - attach a file to the current message draft; it uploads when you send
- File info and file lists
  - opening the file list displays its stable buffer immediately; reopening a
    loaded list refreshes that same buffer while keeping its current contents
    visible
  - stale or malformed file-list responses cannot replace the durable page or
    team file cache, and request failures leave the previous page visible with
    an in-buffer retry action
  - accepted file-list pages merge into the shared cache without evicting
    unrelated files or replacing richer cached objects with list summaries
  - live file-create and deletion events are reconciled with refresh and
    pagination responses, so an older response cannot erase a new file or
    resurrect a removed one
  - live file-unshare events refresh the file through `files.info`; accessible
    files retain their cache and list identity while that request is pending
    and after it succeeds, while explicit not-found or inaccessible responses
    remove them
  - opening file info creates and displays its stable buffer immediately;
    cached metadata remains visible while complete details load in the
    background
  - failed file-info requests keep any cached details visible and offer a
    retry, while late responses cannot recreate a killed buffer
  - complete file-info responses hydrate cached file objects in place, so
    existing file-list snapshots see the new metadata without changing object
    identity
  - file events remain visible during detail refreshes: replacement events
    supersede stale requests, while in-place star changes survive hydration
  - superseded file-info responses cannot mutate newer cached metadata or
    leave the shared detail state stuck refreshing
  - re-opening a file's info and loading file-list pages that contain
    already-cached files merge correctly instead of erroring inside the
    request callback
  - file lists render even when an entry lacks timestamp metadata
    (tombstones, hidden-by-limit files)
  - loading more files no longer duplicates entries that share a
    creation second, and the post-download point search treats the
    filename literally
  - re-running an identical search shows the fresh results instead of
    the first search's cached buffer
  - deleting a scheduled draft tolerates short update timestamps; the
    user-profile buffer shows "not found" instead of a stuck
    "Fetching…" for unresolvable ids; channel info falls back to the
    creator's id when their name is not cached
- File and image downloads
  - curl receives its configuration through a pipe, so closing its input
    cannot leave it waiting for terminal input during message rendering
  - downloading to an existing path asks for confirmation before
    overwriting
  - downloads are written to a temporary sibling file and renamed into
    place on success, so a failed download never deletes or corrupts an
    existing file at the target path

- Reliability fixes
  - synchronous API requests run their success/error handlers, so the
    standard-emoji picker data, attachment action suggestions, and
    dialog external-select suggestions load correctly
  - opening saved items no longer aborts with an unbound-slot error when
    a saved thread reply needs a synchronous permalink lookup (the
    success path now tolerates a request created without a handler)
  - rate-limited (HTTP 429) requests honor no-retry and the retry cap
    instead of requeueing forever, and a malformed Retry-After header
    no longer causes immediate re-execution
  - the retry queue no longer silently drops a second identical
    request from a different feature (whose callbacks would never
    have fired)
  - a failed users.info or bots.info lookup no longer silently
    discards an already-fetched history or thread page — the buffer
    renders with unresolved names instead of never rendering
  - one malformed conversation entry in the unread-counts response no
    longer kills every unread/mention feature for the session
  - app action labels containing backslashes render instead of
    erroring during message display
  - pressing RET on an empty minibuffer when picking a grouped select
    option aborts cleanly instead of signaling a type error
  - company completion links mentions correctly for user names
    containing regexp special characters such as `[`, `+`, or `.`
  - channel renames apply fully even when the event payload omits the
    normalized name (previously the rename half-applied and the team
    channel table was never re-keyed)
  - reconnection after a long disconnect (laptop sleep) falls back to
    a fresh authorization instead of retrying Slack's expired
    reconnect URL for hours
  - reconnecting no longer hammers Slack into rate limiting: the attempt
    count and backoff reset only when Slack says hello on the new
    connection, not when a socket that Slack then refuses opens; a 429's
    Retry-After is honored; and a failed first authorization is retried
    with the same backoff instead of leaving the team disconnected
  - reconnect timers keep a reload-stable method signature, so rebuilding
    the package no longer leaves an older method that schedules the numeric
    backoff delay as though it were a callback function
  - typing indicators no longer leak repeating timers when people type
    in different channels in quick succession (the leaked timers
    erased the echo area every second for the rest of the session)
  - websocket URLs are logged with the workspace token redacted, so
    setting `slack-log-level` to `debug` no longer writes the
    credential to the log buffer
  - download credentials are passed to curl via stdin instead of the
    command line (where other local users could see them), and the
    per-request cookie jar is created 0600 and cleaned up on the
    token-retry path
  - a failed attachment upload reports the failure once and stops,
    instead of erroring from a leaked once-per-second timer until
    Emacs restarts
  - adding or removing a reaction works even when the target message
    has dropped out of the local message cache (previously the emoji
    prompt appeared and then nothing happened)
  - removing a reaction updates the display immediately like adding
    one does, and sharing a message without a comment omits the
    comment payload instead of sending empty blocks
  - running `slack-start` while a previous authorization is pending
    reports "Authorize Already Requested" instead of signaling a type
    error
  - teams registered with cookie-less tokens (xoxp/xoxb) can connect:
    `slack-start` no longer crashes trying to parse a nil cookie
  - `slack-start-and-select` starts disconnected teams again (the
    disconnected check always came back empty, so it skipped straight
    to channel selection)
  - stopping Slack while a connection attempt is pending no longer
    leaves a stale connect-timeout timer that later errors (or pops
    the debugger) against the shut-down connection
  - the do-not-disturb ("Z") indicator works from the bulk DND fetch
    at connect time, not only after a live dnd_updated event
  - the sender-name tooltip shows the user's actual local time (the
    old arithmetic was wrong by hours) and no longer errors when
    hovering bot messages
  - thread fetches no longer send `oldest=nil`, duplicate `oldest`
    parameters, or junk `nil=nil` pairs to conversations.replies
  - partial thread fetches (loading messages missed while
    disconnected, pagination) merge into the thread's reply list
    instead of replacing it, so reopening a thread no longer shows
    only the most recently fetched slice
  - a live reply arriving in a partially loaded thread no longer
    advances the read mark past the unfetched replies, which both
    marked them read on the server and made load-more skip them
    forever
  - opening a permalink to a message far outside loaded history
    paginates correctly: the forward "(load more)" advances through
    the gap instead of refetching the same page and falsely reporting
    "(no more messages)", and the two-direction fetch no longer races
    against itself dropping one direction's messages
  - looking up a thread reply by timestamp fetches the requested
    reply rather than silently returning the thread parent, and
    tolerates rooms missing from the local cache
  - <kbd>p</kbd> in the Activity feed and All threads buffers lands on
    entry starts, so <kbd>RET</kbd> after moving backward opens the
    entry instead of saying "No message at point"
  - a failed or rate-limited history request no longer permanently
    disables "(load more)" in thread and feed buffers, and a buffer
    killed while the request is in flight stays dead instead of being
    re-created by the response (channel, search, and saved-items
    buffers included)
  - loading more threads in the All threads buffer restores point in
    that buffer instead of moving point in whatever buffer the
    response callback happened to land in
  - opening or refreshing All threads displays its stable buffer and primary
    page before missing users finish loading; uncached senders temporarily use
    their stable Slack IDs, and unread state is cleared only after that page
    renders successfully
  - a malformed All threads refresh preserves the visible stale page and
    offers an in-buffer retry instead of remaining stuck in a loading state
  - with two teams sharing a channel name, the unread "New Message"
    marker and first-open positioning operate on the right team's
    buffer instead of whichever buffer claimed the name first
  - messages containing Block Kit image blocks without size metadata
    (common for bot/app posts) render instead of aborting the whole
    message
  - custom emoji aliases whose target name contains the substring
    "alias" resolve correctly on the emojify (Emacs < 29) path
  - a broken or circular custom-emoji alias no longer aborts the rest
    of its emoji download batch
  - Slack-app dialogs with grouped select options work: selecting an
    option no longer signals, and the first press of an " Edit "
    button shows the edit buffer instead of an unrelated buffer
  - dialogs whose payloads carry explicit JSON nulls (e.g.
    `"max_length": null`) open instead of aborting on slot types
  - the saved-items buffer stops paginating at the last page instead
    of re-fetching page one forever and appending duplicate items
  - opening a thread from the pinned-items buffer works (the wrapper
    object was passed where the message was expected)
  - the pinned-items list opens even when the channel contains legacy
    or unknown pin types (they are skipped instead of crashing the
    response handler)
  - pinned-items buffers appear immediately, publish pins before user
    metadata finishes loading, and refresh in place with visible error
    and retry state
  - `slack-file-update` refreshes the file-info buffer it was invoked
    from (it previously sent a malformed request and updated only the
    file-list buffer)
  - `slack-scheduled-messages-show` opens one stable buffer per team
    before the list request finishes; refreshes and successful create or
    delete operations update that same buffer, with a fresh list request
    after any older in-flight response, instead of replacing it
  - the scheduled-messages list tolerates unscheduled drafts in the
    response and shows API or transport failures with a retry action
    instead of a misleading "(No scheduled messages.)"
  - thread replies no longer re-count the parent's @-mention or flag
    the channel unread on every reply, so the modeline mention badge
    stops climbing in active threads
  - notification-eligible messages with empty text (block-only bot
    messages) notify without erroring, so their unread bookkeeping is
    no longer silently lost
  - a reaction on a thread reply that is not in the local cache no
    longer shows up on an unrelated older channel message
  - custom notification predicates honor `slack-notify-keep` (the
    persistent variant really persists), and one-shot predicates are
    no longer consumed by your own messages or by background history
    scans without an alert ever firing

### Keybindings

Slack buffers combine a read-only message area with an editable input
prompt, so printable keys must not be bound in the major-mode maps
(`slack-message-buffer-mode-map`, …): those apply buffer-wide and
would shadow typing at the prompt. Instead, message-level commands
live in `slack-message-keymap`, which is attached as a text property
to rendered messages only — press `r` (reply), `t` (thread), `e`
(edit), `d` (delete), etc. while point is on a message, and the same
keys self-insert at the prompt. Message commands remain available on
timestamps, reactions, and links too. Each button's own bindings, such
as `RET`, take precedence.

In Activity, `u` toggles the unread filter everywhere, including on
message text and buttons. Use `U` on a message to toggle its thread
subscription (`U` in All Threads retains its unfollow action).
Keeping these keys distinct prevents moving point from
changing an unread-filter command into a subscription change.

Each interactive mode also has its own message-region map inheriting
from `slack-message-keymap`, for bindings that should differ per
buffer type: `slack-message-buffer-message-keymap`,
`slack-thread-message-buffer-message-keymap`, and
`slack-activity-feed-buffer-message-keymap`. Bind printable keys
there; reserve the mode maps for modifier combinations. Buffers pick
the map via the buffer-local variable `slack-buffer-message-keymap`.
- thread sync suggestion: when a thread exceeds
  `slack-thread-suggest-sync-threshold` messages (default 20) and the
  recent ones alternate between two or three people, the thread buffer
  shows a one-time hint that a quick sync might resolve things faster;
  turn it off with `slack-thread-suggest-sync`

### Tip

If your Slack team has a huge number of public channels, you may find
you hit your token rate limit. If that happens, set `(setq
slack-quick-update t)`: it will avoid the hit of rate limiting at
expense of functionality (like you will not have all public channel
available and search will not display room names when it doesn't know
about them).

## Notification

See [alert](https://github.com/jwiegley/alert).

## Org mode integration

`slack-org-link.el` provides the `emacs-slack:` Org link type, backed by
Slack permalinks:

```elisp
(require 'slack-org-link)
```

- `org-store-link` in a message, thread, search result or pinned item buffer
  stores an `[[emacs-slack:https://myteam.slack.com/archives/...][...]]` link
- following the link opens the message in emacs-slack and, when the team or
  room is not available, falls back to the system browser
  (`slack-org-open-in-browser-fallback`)
- exporting to HTML/Markdown emits the permalink as a real `https` link
- `slack-org-link-at-point` returns the link for the message at point, for
  use in `org-capture-templates`
- the `TEAMID|ROOMID|ts:TS` links written by the
  [ol-emacs-slack](https://github.com/ag91/ol-emacs-slack) package still
  work; the old `ol/...` function names are kept as obsolete aliases

`slack-org-alert.el` (optional) captures message alerts as Org TODO headings
so you can manage messages from the Org agenda. It is disabled until you
set the target file:

```elisp
(require 'slack-org-alert)
(setq slack-org-alert-file "~/agenda/Slack.org")
(slack-org-alert-setup)
(add-to-org-agenda-files "~/agenda/Slack.org")
```

Duplicate alerts are skipped (one heading per message), and
`slack-org-agenda-mark-all-done` marks every entry tagged with
`slack-org-alert-tag` (default `slack`) done in an agenda buffer. See
`slack-org-alert-heading-format`, `slack-org-alert-tag` and
`slack-org-alert-file` for customization.

## Extensions

- [helm-slack](https://github.com/yuya373/helm-slack)
- [ol-emacs-slack](https://github.com/ag91/ol-emacs-slack)
  (superseded: the Org link support now lives here, see
  "Org mode integration" above)

## How to debug

Please set `(setq slack-log-level 'debug)` to see useful messages that
may help pin point your issue. If you plan to add that to an issue,
make sure to edit out credentials. 

You can also use `(setq slack-log-level 'trace)`, but that only if you
need it because it will overwhelm your minibuffer with messages.

Every websocket event is also written to a per-workspace buffer named
`*slack-event-log: WORKSPACE*`. `slack-event-log-max-size` caps each of
these buffers (one million characters by default); once a buffer passes
the limit its oldest half is deleted. Set it to `nil` for no limit.

## Contributing

Please open an issue or better pull request for things that trouble you. 
## Dependencies

- [Alert](https://github.com/jwiegley/alert)
- [circe](https://github.com/jorgenschaefer/circe) (for the Linewise User
  Interface library).
- [Emojify](https://github.com/iqbalansari/emacs-emojify) (optional)
- [Oauth2](https://github.com/emacsmirror/oauth2/blob/master/oauth2.el)
  - do `package install`
- [request](https://github.com/tkf/emacs-request)
- [websocket](https://github.com/ahyatt/emacs-websocket)

## Similar projects

- https://github.com/wee-slack/wee-slack
