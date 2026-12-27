-- Look up a running app without walking every process on the system.
--
-- `hs.application.get()` wraps `hs.application.find()`, which enumerates every
-- running application and builds an accessibility object for each one. An AX
-- query against a process that cannot answer -- one that is hung, or SIGSTOPped
-- -- blocks until the AX timeout. Since these hotkeys call this on every press,
-- and Hammerspoon's event taps share the same Lua thread, one stuck app adds
-- latency to app switching *and* to every keystroke on the machine.
--
-- That is not hypothetical: on 2026-08-10 a SIGSTOPped Microsoft AutoUpdate,
-- stopped for over two days, made `hs.application.runningApplications()` take
-- more than 60 seconds, and the whole machine felt sluggish as a result.
--
-- `applicationsForBundleID()` maps to NSRunningApplication's
-- runningApplicationsWithBundleIdentifier:, a direct lookup that never touches
-- another app's accessibility interface. Every appName below is a bundle ID,
-- so the fast path always applies.
--
-- The name fallback is skipped for bundle IDs, and that is the point rather
-- than an optimisation. A bundle lookup returns nothing in two cases: the ID
-- is wrong, or -- far more commonly -- the app simply is not running. In the
-- second case falling through cost a full enumeration on *every* press of a
-- hotkey for a not-currently-running app: measured at 114 ms across 98 apps
-- with nothing hung, and it is exactly the path that took 60+ seconds with a
-- SIGSTOPped app on it.
--
-- Falling through cannot help there anyway. `hs.application.get()` matches on
-- bundle ID or name, so if the bundle lookup found nothing, the only way the
-- name lookup finds something is if an app is literally *named* "io.mpv".
-- A dot is the test because bundle IDs are reverse-DNS and app names are not;
-- a plain name like 'mpv' keeps the old behaviour.
--
-- One case the bundle lookup misses: an app started from a shell by its
-- executable (mpv as `mpv file`, or Homebrew's /opt/homebrew/bin/mpv)
-- reports no bundle ID at all, so 'io.mpv' found nothing while mpv ran,
-- and hyper+m went on to the next app in its list (2026-10-03). Such apps
-- are kept in `bundlelessApps' below, under the ID in their bundle's
-- Info.plist when they have one, else under their name.
function getApp(appName)
    local apps = hs.application.applicationsForBundleID(appName)
    if apps and #apps > 0 then
        return apps[1]
    end

    if appName:find(".", 1, true) then
        return bundlelessApp(appName)
    end

    return hs.application.get(appName)
end

--- Running apps that report no bundle ID, by the ID their bundle's
--- Info.plist names: for each, its instances, activated last first. Filled
--- from activations and, at load, from the windows on screen, never by
--- walking every app (see getApp), so an app with no window on screen when
--- Hammerspoon loads is found from its next activation on.
---
--- Only regular apps (kind() 1, a Dock icon) are taken. mpv playing audio
--- alone has no window and runs as an accessory app (kind() 0), and hyper+m
--- must pass it over for the mpv showing a video; read without asking mpv
--- anything (2026-10-03, two mpv processes side by side).
bundlelessApps = {}
local bundleIdOfPath = {}

local function bundlelessKey(app)
    local ok, bid, path = pcall(function() return app:bundleID(), app:path() end)
    if not ok or bid ~= nil or not path then return nil end
    local id = bundleIdOfPath[path]
    if id == nil then
        local info = path:match("%.app$") and hs.application.infoForBundlePath(path)
        id = info and info.CFBundleIdentifier or false
        bundleIdOfPath[path] = id
    end
    return id or nil
end

local function regularRunning(app)
    local ok, yes = pcall(function() return app:isRunning() and app:kind() == 1 end)
    return ok and yes
end

function bundlelessNote(app)
    local id = app and bundlelessKey(app)
    if not id then return end
    local list = bundlelessApps[id] or {}
    local pid = app:pid()
    for i = #list, 1, -1 do
        local ok, same = pcall(function() return list[i]:pid() == pid end)
        if not ok or same or not regularRunning(list[i]) then table.remove(list, i) end
    end
    if regularRunning(app) then table.insert(list, 1, app) end
    bundlelessApps[id] = list
end

function bundlelessApp(id)
    for _, app in ipairs(bundlelessApps[id] or {}) do
        if regularRunning(app) then return app end
    end
    return nil
end

-- Global, so it is not collected.
-- The watcher can hand over no app at all for such an app: on 2026-10-04 an
-- mpv started from a shell was activated, Hammerspoon logged "Unable to
-- fetch NSRunningApplication for pid" for it, and it never reached the list,
-- so hyper+m went on to Paseo. An activated app is the frontmost one, which
-- is then asked for instead (that lookup does find mpv).
bundlelessWatcher = hs.application.watcher.new(function(_, event, app)
    if event == hs.application.watcher.activated then
        bundlelessNote(app or hs.application.frontmostApplication())
    elseif event == hs.application.watcher.launched then
        bundlelessNote(app)
    end
end)
bundlelessWatcher:start()
do
    -- Front to back, so the frontmost instance is noted last and wins.
    local stack = Screens.windowStack()
    local seen = {}
    for i = #stack, 1, -1 do
        local pid = stack[i].pid
        if not seen[pid] then
            seen[pid] = true
            bundlelessNote(hs.application.applicationForPID(pid))
        end
    end
    -- An app fullscreen in a Space not showing has no window in that list.
    bundlelessNote(hs.application.frontmostApplication())
end
-- Nor is it activated before the first press that wants it, which left
-- hyper+m going to Paseo after every reload while mpv played fullscreen. So
-- the full list comes from LaunchServices too, through `lsappinfo list' in
-- its own process (30 ms, measured 2026-10-04): never walking every app in
-- here (see getApp), and never holding up the load. Each app is a block of
-- lines; the ones wanted have `bundleID=[ NULL ]' and `type="Foreground"'.
bundlelessSeedTask = hs.task.new("/usr/bin/lsappinfo", function(code, out)
    if code ~= 0 or not out then return end
    local noBundle = false
    for line in out:gmatch("[^\n]+") do
        if line:match("^%s*%d+%) ") then
            noBundle = false
        elseif line:find("bundleID=%[ NULL %]") then
            noBundle = true
        elseif noBundle and line:find('type="Foreground"') then
            local pid = tonumber(line:match("pid = (%d+)"))
            if pid then bundlelessNote(hs.application.applicationForPID(pid)) end
        end
    end
end, { "list" })
bundlelessSeedTask:start()

-- Find which app is making app-switching slow.
--
-- `toggleFocus` calls app:isFrontmost() and app:activate(), which are
-- accessibility round-trips to the *target* app. An app that is slow to answer
-- -- busy, hung, or paged out into the compressor -- makes its own hotkey feel
-- laggy, and any code that enumerates all apps feel laggy for everything.
--
-- Run `axLatencyReport()` from the Hammerspoon console while things feel slow.
-- Anything over ~50 ms is suspect; hundreds of ms is your culprit.
function axLatencyReport(limit)
    limit = limit or 20

    local rows = {}
    for _, app in ipairs(hs.application.runningApplications()) do
        local name = app:name() or app:bundleID() or "?"
        local t = hs.timer.absoluteTime()
        -- Cheap AX query: forces a round-trip without changing any state.
        pcall(function() return app:isFrontmost() end)
        local ms = (hs.timer.absoluteTime() - t) / 1e6
        table.insert(rows, { name = name, ms = ms })
    end

    table.sort(rows, function(a, b) return a.ms > b.ms end)

    local out = { string.format("%-34s %10s", "APP", "AX ms") }
    for i = 1, math.min(limit, #rows) do
        table.insert(out, string.format("%-34s %10.1f", rows[i].name:sub(1, 34), rows[i].ms))
    end
    table.insert(out, string.format("(%d apps; anything over ~50 ms is worth a look)", #rows))

    local report = table.concat(out, "\n")
    print(report)
    return report
end

function focusAppYabai(appName)
    local app = getApp(appName)
    if app then
        local mainWindow = app:mainWindow()
        if mainWindow then
            local windowID = mainWindow:id()
            hs.execute("/opt/homebrew/bin/yabai -m window --focus " .. windowID)
            -- brishz_eval_hs("yabai -m window --focus " .. windowID)
        end
    end
end

function focusApp(appName)
    local launch_p = false

    local app = nil
    app = getApp(appName)

    if app then
        if app:isFrontmost() then
        else
            app:activate()
        end
    else
        if launch_p then
            hs.application.launchOrFocus(appName)
            app = getApp(appName)
        end
    end
end

--- * Recent apps
--
-- The apps activated most recently, newest first, one entry per process,
-- across every screen. A hide chooses where to return per screen
-- (screenReturnTarget, below, for the app hotkeys' second press and the
-- kitty toggle); this list is its last resort, and recentAppsByScreen keeps
-- the same kind of list per screen. An application watcher feeds it on
-- every activation, so it follows every switch, whatever made it, and
-- keeping it asks no app anything: hs.window.orderedWindows asks every
-- process through Accessibility, and the "Handy Web Content" processes take
-- 1.5 s each to answer.
--
-- Apps that take focus for a moment and give it back are left out, so they
-- never become a return target: Maccy's popup (hyper+v is a passthrough
-- key), Handy's dictation overlay (cmd+'), and Hammerspoon itself, for
-- its choosers. A password dialog (sudo's
-- askpass, say) does get in, and is gone by the next hide; the entries
-- behind it are why this is a list and not one app.
recentAppsTransient = {
    -- Active for some 10 ms when core/secure-input.lua frees Secure Input.
    ["com.apple.controlcenter"] = true,
    --- This app: Hammerspoon, or our DroppedSpoon fork.
    [hs.processInfo.bundleID] = true,
    ["org.p0deje.Maccy"] = true,
    ["org.nightmachinary.YMaccy"] = true, --- our fork of Maccy
    ["com.pais.handy"] = true,
    -- Screen Decor (core/screen-decor.lua) takes focus for a moment while it
    -- covers an empty desktop before a kitty panel show.
    ["night.screen-decor"] = true,
}

recentApps = {}
local recentAppsMax = 8

function recentAppsPush(app)
    local ok, bid, pid = pcall(function() return app:bundleID(), app:pid() end)
    if not ok or not pid or recentAppsTransient[bid] then return end
    for i = #recentApps, 1, -1 do
        local okp, same = pcall(function() return recentApps[i]:pid() == pid end)
        if not okp or same then table.remove(recentApps, i) end
    end
    table.insert(recentApps, 1, app)
    recentApps[recentAppsMax + 1] = nil
end

--- The recent apps, newest first, less those skip(bundleID, pid) rejects.
--- Read it at press time: the switch the press causes updates the list.
--- `from', when given, is read instead of recentApps: a copy taken at press
--- time by screenReturnSnapshot, for a choice made later.
function recentAppsCandidates(skip, from)
    local list = {}
    for _, a in ipairs(from or recentApps) do
        local ok, keep = pcall(function() return not (skip and skip(a:bundleID(), a:pid())) end)
        if ok and keep then list[#list + 1] = a end
    end
    return list
end

--- Whether `app' can take focus back: still running, and not hidden (you
--- hid it on purpose). A dead hs.application raises or answers nil, hence
--- the pcall. isHidden is one Accessibility query to that app alone.
function appReturnUsable(app)
    local ok, usable = pcall(function() return app:isRunning() and not app:isHidden() end)
    return ok and usable or false
end

--- ** Recent apps per screen
--
-- A hide returns you to the previous app *on the screen you were on*: with
-- one list for every screen, hiding an app on the laptop could hand focus to
-- whatever was last used on the monitor. recentAppsByScreen[uuid] is the
-- same kind of list as recentApps, one per screen. The registry's `focus'
-- event (core/screens.lua) files the frontmost app under the screen of its
-- own front window, read from CoreGraphics' window list once focus has
-- settled after an activation, or after focus moved between two windows of
-- one app. It used to be the screen hs.screen.mainScreen() named, which
-- falls behind focus: Brave brought forward on the monitor was filed under
-- the laptop, and hiding an app on the laptop then returned to Brave.
recentAppsByScreen = {}

-- pid -> the key of the screen it was filed under last: where its front
-- window was when it was last in use. One entry per process ever filed.
recentAppsLastScreen = {}

local function screenKey(screen)
    local ok, u = pcall(function() return screen:getUUID() end)
    return ok and u and u:upper() or nil
end

function recentAppsPushOn(app, screen)
    local key = screen and screenKey(screen)
    local ok, bid, pid = pcall(function() return app:bundleID(), app:pid() end)
    if not key or not ok or not pid or recentAppsTransient[bid] then return end
    local list = recentAppsByScreen[key] or {}
    recentAppsByScreen[key] = list
    for i = #list, 1, -1 do
        local okp, same = pcall(function() return list[i]:pid() == pid end)
        if not okp or same then table.remove(list, i) end
    end
    table.insert(list, 1, app)
    list[recentAppsMax + 1] = nil
    recentAppsLastScreen[pid] = key
end

-- Global, so it is not collected.
recentAppsWatcher = hs.application.watcher.new(function(_, event, app)
    if event ~= hs.application.watcher.activated or not app then return end
    recentAppsPush(app)
end)
recentAppsWatcher:start()
-- An app with no window on screen is not filed: the screen would be a
-- guess, and a hide passes over such an app anyway.
Screens.on("focus", function(app, screen, fromWindow)
    if app and fromWindow then recentAppsPushOn(app, screen) end
end)
do
    local front = hs.application.frontmostApplication()
    if front then
        recentAppsPush(front)
        local stack = Screens.windowStack()
        local s = Screens.windowScreenOf(front:pid(), stack)
        if s then recentAppsPushOn(front, s) end
    end
end

--- The recent-apps lists for screenReturnTarget's `snap', copied now, since
--- every activation changes them in place. It asks no app anything, so a key
--- handler can take it and leave the choice, with its window-list read, to
--- a timer.
function screenReturnSnapshot(screen)
    local function copy(t) return table.move(t, 1, #t, 1, {}) end
    local key = screen and screenKey(screen)
    return {
        screen = screen,
        byScreen = copy((key and recentAppsByScreen[key]) or {}),
        recent = copy(recentApps),
    }
end

--- Where a hide returns to, for the app hotkeys' second press and kitty's
--- toggle (screenReturnTarget, below): `hide_return_policy', in config.lua.

function screenReturnPolicy()
    local p = hide_return_policy
    if p == "screen" or p == "summoner" then return p end
    print("hide_return_policy: unknown value " .. tostring(p) .. " (using screen)")
    return "screen"
end

--- Where focus should go when the app with pid `skipPid' leaves `screen':
---   { app = <hs.application>, window = <hs.window or nil>, why = "..." }
--- or nil. In order:
---   1. the newest app filed under `screen' that still has a normal window
---      there. CoreGraphics' on-screen list leaves out windows in Spaces
---      that are not showing, so an app with no window in it at all is
---      taken on its record, if appReturnUsable, if `screen' is where it was
---      filed last (recentAppsLastScreen), and if either `screen' shows a
---      native fullscreen Space (the frontmost app's focused window is
---      fullscreen there: the rest of the screen is in other Spaces) or the
---      app's own focused window, asked over Accessibility, is on `screen'
---      and not minimized (a fullscreen Emacs while the screen shows the
---      Space of the app being hidden). Otherwise such an app is passed
---      over: it is an app with every window closed or minimized, and
---      activating it would show nothing. A hidden app filed there last is
---      taken in its turn, and unhidden: it used to be passed over (you hid
---      it), and hyper+x, hyper+l, hyper+/, hyper+l, hyper+l, hyper+x then
---      went to Brave on the other screen rather than to Telegram, hidden by
---      the second hyper+l but the laptop's previous app (2026-10-03);
---   2. the frontmost normal window on `screen' of any other app, for apps
---      used before the last reload or pushed out of the list;
---   3. the newest usable app anywhere, the old rule, when nothing else is
---      on that screen: focus has to go somewhere.
--- `window' is set when the app's front window is on another screen, so
--- bringing the app forward would land there: that window is focused
--- instead, and an app whose window cannot be fetched is passed over. In
--- panel mode kitty is never a target: the panel is summoned with hyper+z,
--- not returned to. It used to be taken on its record and shown again, and
--- hyper+x, hyper+x then brought the panel up (2026-10-03).
--- `skipBid' rejects one more bundle id (kitty's own toggle passes kitty).
--- `snap', from screenReturnSnapshot, stands in for the recent-apps lists
--- as they were when it was taken, for a choice made after a switch has
--- updated them. `stack' is a Screens.windowStack() to reuse.
--- With hide_return_policy "summoner" only step 3 is taken.
--- One CoreGraphics read (Screens.windowStack) per call, unless `stack' is
--- given or the policy is "summoner". A window in that list belongs to a
--- running app that is not hidden, so steps 1 and 2 ask an app over
--- Accessibility only about the one they settle on: for its windows
--- (Screens.entryWindow) when its front window is on another screen, and in
--- the fullscreen case whether it is hidden. An app with no window in the
--- list costs the queries in leavingFullscreen (once) and ownWindowHere
--- (per such app), below, plus whether it is hidden. Step 3 asks each
--- candidate whether it is hidden until one is not.
local screenReturnOnScreen

function screenReturnTarget(screen, skipPid, skipBid, snap, stack)
    local panelKitty = kitty_hotkey_mode == "panel" and "net.kovidgoyal.kitty" or nil
    local function skip(pid, bid)
        return pid == skipPid or (skipBid and bid == skipBid) or (panelKitty and bid == panelKitty)
    end
    local summoner = screenReturnPolicy() == "summoner"
    local t = (not summoner) and screenReturnOnScreen(screen, skip, snap, stack or Screens.windowStack())
    if t then return t end

    local why = summoner and "the app you came from" or "nothing else on this screen"
    for _, a in ipairs(recentAppsCandidates(function(bid, pid) return skip(pid, bid) end, snap and snap.recent)) do
        if appReturnUsable(a) then return { app = a, why = why } end
    end
    return nil
end

-- Steps 1 and 2 of screenReturnTarget: its first choice, or nil.
function screenReturnOnScreen(screen, skip, snap, stack)
    local key = screen and screenKey(screen)

    -- Per pid: its first normal window anywhere, and its first on `screen'.
    local frontOf, onScreenOf = {}, {}
    for _, e in ipairs(stack) do
        if Screens.isNormalEntry(e) then
            if not frontOf[e.pid] then frontOf[e.pid] = e end
            if not onScreenOf[e.pid] then
                local s = Screens.screenOfFrame(e.frame)
                if s and screen and s:id() == screen:id() then onScreenOf[e.pid] = e end
            end
        end
    end

    -- Whether `screen' shows a native fullscreen Space, by the frontmost
    -- app's focused window: the app being left, for an app hotkey. Two
    -- Accessibility queries to it (three when it is fullscreen), asked at
    -- most once and only when step 1 meets an app with no window on the
    -- screen. hs.spaces.spaceType would answer too, but took 21 to 37 ms
    -- here.
    local fullscreenHere = nil
    local function leavingFullscreen()
        if fullscreenHere == nil then
            local ok, full = pcall(function()
                local w = hs.application.frontmostApplication():focusedWindow()
                return w ~= nil and w:isFullScreen() and (screen == nil or w:screen():id() == screen:id())
            end)
            fullscreenHere = ok and full == true
        end
        return fullscreenHere
    end

    -- Whether `app''s own focused window is on `screen' and not minimized,
    -- over Accessibility, which, unlike CoreGraphics' on-screen list, also
    -- sees windows in Spaces that are not showing: a fullscreen Emacs while
    -- the screen shows the desktop Space of the app being hidden (seen
    -- 2026-10-03, 1.4 ms for Emacs).
    -- The window, or nil.
    local function ownWindowHere(app)
        if not screen then return nil end
        local ok, w = pcall(function()
            local w = app:focusedWindow() or app:mainWindow()
            if w ~= nil and not w:isMinimized() and w:screen():id() == screen:id() then return w end
            return nil
        end)
        return ok and w or nil
    end

    local function landing(app, pid, why, onRecord)
        local e = onScreenOf[pid]
        if not e then
            if not (onRecord and key and recentAppsLastScreen[pid] == key) then return nil end
            -- Hidden, by a hotkey's second press most likely: its windows
            -- come back where they were, on this screen.
            local okh, hidden = pcall(function() return app:isRunning() and app:isHidden() end)
            if okh and hidden then return { app = app, why = why .. ", hidden until now" } end
            if not appReturnUsable(app) then return nil end
            why = why .. ", in another Space"
            if not frontOf[pid] and leavingFullscreen() then return { app = app, why = why } end
            -- With a window showing on another screen, bringing the app
            -- forward would land there, so this window is focused instead.
            local w = ownWindowHere(app)
            if w then return { app = app, window = frontOf[pid] and w or nil, why = why } end
            return nil
        end
        local t = { app = app, why = why }
        if frontOf[pid] ~= e then
            t.window = Screens.entryWindow(e)
            if not t.window then return nil end
        end
        return t
    end

    for _, a in ipairs((snap and snap.byScreen) or (key and recentAppsByScreen[key]) or {}) do
        local ok, pid, bid = pcall(function() return a:pid(), a:bundleID() end)
        if ok and not skip(pid, bid) then
            local t = landing(a, pid, "last used on this screen", true)
            if t then return t end
        end
    end

    if screen then
        for _, e in ipairs(Screens.normalWindowsOn(screen, nil, stack)) do
            local app = hs.application.applicationForPID(e.pid)
            local ok, bid = pcall(function() return app and app:bundleID() end)
            if app and ok and not skip(e.pid, bid) and not recentAppsTransient[bid] then
                local t = landing(app, e.pid, "front window on this screen")
                if t then return t end
            end
        end
    end
    return nil
end

-- One console line per press, so a slow switch can be traced to where the
-- time went: waiting for hyper mode to be entered (a key pressed right after
-- hyper waits for all of it), the handler itself, or the target app, whose
-- activation macOS reports after the handler returns. appSwitchWatcher
-- finishes the line when the activation arrives, or a timer says it never
-- did. Global, like kittyFocusWatcher, so it is not collected.
local appSwitchPending = nil

local function appSwitchMs(from, to)
    return (to - from) / 1e6
end

-- "x 12.3 ms after hyper went down (entering took 4.5: keys 3.0, entered() 1.5)",
-- or "" when hyper is not down.
local function appSwitchHyperNote(t0)
    local m = hyper_mode
    if not (m and m.modality and m.modality.down_p and m.downAt) then return "" end
    local note = string.format("; %.1f ms after hyper went down (entering took %.1f",
                               appSwitchMs(m.downAt, t0), m.downMs or -1)
    if m.enteredAt and m.enteredAt >= m.downAt then
        note = note .. string.format(": keys %.1f, entered() %.1f", appSwitchMs(m.downAt, m.enteredAt),
                                     (m.downMs or 0) - appSwitchMs(m.downAt, m.enteredAt))
    end
    return note .. ")"
end

--- ** Not landing on a floating window
--
-- Bringing an app forward raises its front window, and that can be a
-- floating one: a browser's Picture-in-Picture video floats above its
-- normal windows, so hyper+/ handed the keyboard to the video rather than
-- to Brave. So once an app this file (or kitty's toggle) brought forward
-- has activated, if its focused window floats above CoreGraphics layer 0,
-- the app's front normal window (Screens.isNormalEntry) is focused instead.
--
-- The layer is the test. Chromium's PiP window reports itself as an
-- AXStandardWindow with the usual buttons (AeroSpace's recorded
-- Accessibility dumps of Brave, Chrome and Edge PiP windows, upstream), so
-- isStandard() passes it; its layer is 3 (Chromium's kFloatingWindow maps to
-- kCGFloatingWindowLevel). Its title is localized and differs between
-- browsers, so that is no test either.
--
-- Dialogs are left alone. A sheet should be: Accessibility treats it as a
-- child of its window, so the focused window is the parent (unmeasured
-- here). An app-modal dialog sits at the modal-panel level while its app
-- runs the modal session (NSModalPanelWindowLevel in AppKit; what layer a
-- real one reads at here is unmeasured), so windows at or above
-- kModalPanelLayer are left alone, and so is any window whose subrole says
-- it is a dialog, whatever its layer.
--
-- A check runs only while its app is still frontmost and no newer switch
-- has started (appFloatingSupersede): otherwise it would pull focus back to
-- an app the user has just left. Then it costs one Accessibility query to
-- that app alone (its focused window), after the activation and not in the
-- key handler. A window any earlier window-list read saw at layer 0 ends it
-- there; anything else costs one CoreGraphics read, and only a floating
-- window pays for more.
--
-- The delay lets the app settle its key window after macOS reports it
-- active.
local kFloatingCheckDelay = 0.05

-- kCGModalPanelWindowLevel, from the SDK's CGWindowLevel.h.
local kModalPanelLayer = 8

-- `app_focus_skip_floating_p' turns the check off, and `appFloatingIntended'
-- lists apps it leaves alone; both in config.lua.

-- Bumped by every switch this config starts; a check scheduled under an
-- older value is dropped.
local appFloatingGen = 0

local function appCancelHyperFocusRestore()
    -- Cancel at intent time: the old app can still be active while macOS
    -- asynchronously brings the requested app/window forward.
    prevFocusedElement = nil
    if HyperFocusRestore then HyperFocusRestore.cancel() end
end

--- Drops every floating check still waiting: call it when a key moves focus
--- some other way (hyper+z, hyper+;).
function appFloatingSupersede()
    appCancelHyperFocusRestore()
    appFloatingGen = appFloatingGen + 1
end

-- Focuses `w' and says whether `app''s focused window is now `w', trying
-- once more after raising it: the floating window may keep the keyboard.
local function appFocusWindowChecked(app, w)
    local id = w:id()
    local function took()
        local ok, fw = pcall(function() return app:focusedWindow() end)
        return ok and fw ~= nil and fw:id() == id
    end
    pcall(function() w:focus() end)
    if took() then return true end
    pcall(function() w:raise() w:focus() end)
    return took()
end

--- `gen' is appFloatingGen when the check was scheduled; nil (from the
--- console) checks regardless.
function appFocusOffFloating(app, label, gen)
    if not app_focus_skip_floating_p then return end
    if gen ~= nil and gen ~= appFloatingGen then return end
    -- NSRunningApplication's own flag: asks the app nothing.
    local okf, front = pcall(function() return app:isFrontmost() end)
    if not (okf and front) then return end
    local okb, bid = pcall(function() return app:bundleID() end)
    if not okb or appFloatingIntended[bid] then return end
    local ok, fw = pcall(function() return app:focusedWindow() end)
    if not ok or not fw then return end
    local id = fw:id()
    if Screens.layerOf(id) == 0 then return end

    local stack = Screens.windowStack()
    local layer = nil
    for _, e in ipairs(stack) do
        if e.id == id then layer = e.layer break end
    end
    if not layer or layer == 0 or layer >= kModalPanelLayer then return end
    local oks, sub = pcall(function() return fw:subrole() end)
    if oks and (sub == "AXDialog" or sub == "AXSystemDialog") then return end

    local pid = app:pid()
    for _, e in ipairs(stack) do
        if e.pid == pid and e.id ~= id and Screens.isNormalEntry(e) then
            local w = Screens.entryWindow(e)
            if w then
                local took = appFocusWindowChecked(app, w)
                print(string.format("%s: %s: focus was on a floating window (layer %d); %s", label,
                                    app:name() or "?", layer,
                                    took and "moved to its front normal window"
                                         or "its front normal window would not take focus"))
                return
            end
        end
    end
end

-- pid -> { label, gen, by }: activations this file caused, to check once
-- they arrive. An entry lapses after a second, so a later activation of the
-- same app (the user clicking its PiP video, say) is left alone.
local appFloatingPending = {}
local kFloatingPendingSeconds = 1

--- Check `app' with appFocusOffFloating once it has activated. An app that
--- is in front already gets no activation to wait for, so it is checked
--- straight away: kitty's own hide hands focus to the app that was in front
--- before kitty, which is often the one its toggle then returns to.
function appCheckFloatingOnActivation(app, label)
    appFloatingSupersede()
    local gen = appFloatingGen
    local ok, pid = pcall(function() return app:pid() end)
    if not ok or not pid then return end
    local okf, front = pcall(function() return hs.application.frontmostApplication():pid() end)
    if okf and front == pid then
        hsAfter(kFloatingCheckDelay, function() appFocusOffFloating(app, label, gen) end)
        return
    end
    appFloatingPending[pid] = { label = label, gen = gen, by = hs.timer.secondsSinceEpoch() + kFloatingPendingSeconds }
end

-- Global, so it is not collected.
appFloatingWatcher = hs.application.watcher.new(function(_, event, app)
    if event ~= hs.application.watcher.activated or not app then return end
    local pid = app:pid()
    local p = appFloatingPending[pid]
    if not p then return end
    appFloatingPending[pid] = nil
    if hs.timer.secondsSinceEpoch() > p.by then return end
    hsAfter(kFloatingCheckDelay, function() appFocusOffFloating(app, p.label, p.gen) end)
end)
appFloatingWatcher:start()

appSwitchWatcher = hs.application.watcher.new(function(_, event, app)
    local p = appSwitchPending
    if not p or event ~= hs.application.watcher.activated or not app or app:pid() ~= p.pid then return end
    appSwitchPending = nil
    print(string.format("appHotkey: %s: activated %.1f ms after the handler started (handler %.1f ms%s)",
                        p.name, appSwitchMs(p.t0, hs.timer.absoluteTime()), p.handlerMs, p.hyperNote))
end)
appSwitchWatcher:start()

-- How an app hotkey brings its app forward: `app_hotkey_activate_via_ax_p',
-- in config.lua.

local function appBringForward(app)
    -- Only a hidden app: unhide() on a visible Brave cost its browser window
    -- the keyboard, whichever call followed (config.lua). isHidden() reads
    -- NSRunningApplication and asks the app nothing.
    if app:isHidden() then app:unhide() end
    if app_hotkey_activate_via_ax_p
        or (app_hotkey_activate_via_ax_apps and app_hotkey_activate_via_ax_apps[app:bundleID()]) then
        return app:activate()
    end
    return app:_bringtofront(false)
end

--- Carries out a screenReturnTarget: a window on the screen through
--- hs.window:focus (one app's Accessibility),
--- and otherwise the app through appBringForward, which asks it nothing and
--- so may raise a floating window: that is checked once the app activates.
function screenReturnFocus(t, label)
    appCancelHyperFocusRestore()
    if t.window and pcall(function() t.window:focus() end) then return end
    appCheckFloatingOnActivation(t.app, label)
    appBringForward(t.app)
end

--- What Screens.focusNext (hyper+;) focuses when `screen' shows no normal
--- window, as a screenReturnTarget-shaped table, or nil:
---   1. screenReturnOnScreen: the screen's own recent apps, including one
---      whose window is in a Space the screen is not showing;
---   2. the newest app anywhere (recent apps, then every other regular app)
---      whose own focused (or main) window is on `screen' and not
---      minimized, over Accessibility: a fullscreen app in another Space of
---      that screen that was never filed under it.
--- hs.spaces.windowsForSpace lists another Space's window ids, but neither
--- CoreGraphics' list (hs.window.list, with or without its `allWindows'
--- flag) nor any app's Accessibility windows returned one of them
--- (2026-10-04), so the ids cannot be mapped to an app; step 2 asks the apps
--- instead. It costs one or two queries per app until one matches: 53 ms
--- for eleven apps and no match (2026-10-04).
--- Panel-mode kitty is skipped, as in screenReturnTarget.
function screenFocusFallback(screen, stack)
    local t = screenReturnOnScreen(screen, screenSkipPanelKitty, nil, stack or Screens.windowStack())
    if t then return t end
    return screenAppWindowOn(screen)
end

-- Whether to leave an app out of the searches above: panel-mode kitty.
function screenSkipPanelKitty(pid, bid)
    return kitty_hotkey_mode == "panel" and bid == "net.kovidgoyal.kitty"
end

--- Step 2 of screenFocusFallback on its own: the newest app (recent apps,
--- then every other regular app) whose focused (or main) window is on
--- `screen', not minimized, and passes accept(window) when given, as a
--- screenReturnTarget-shaped table, or nil. Its window may be in a Space the
--- screen is not showing. ScreenDecor (core/screen-decor.lua) uses it to
--- find a fullscreen app there.
function screenAppWindowOn(screen, accept)
    local skip = screenSkipPanelKitty
    -- Recent apps first, then every other regular app: the recent lists
    -- start empty after a reload, and a fullscreen Paseo on the laptop was
    -- missed that way (2026-10-04).
    local candidates, seen = recentAppsCandidates(function(bid, pid) return skip(pid, bid) end), {}
    for _, a in ipairs(candidates) do pcall(function() seen[a:pid()] = true end) end
    for _, a in ipairs(hs.application.runningApplications()) do
        local ok, pid, bid, kind = pcall(function() return a:pid(), a:bundleID(), a:kind() end)
        if ok and kind == 1 and not seen[pid] and not skip(pid, bid) and not recentAppsTransient[bid] then
            candidates[#candidates + 1] = a
        end
    end
    for _, a in ipairs(candidates) do
        if appReturnUsable(a) then
            local ok, w = pcall(function()
                local w = a:focusedWindow() or a:mainWindow()
                if w ~= nil and not w:isMinimized() and w:screen():id() == screen:id()
                    and (accept == nil or accept(w)) then return w end
                return nil
            end)
            if ok and w then return { app = a, window = w, why = "its window is here, in another Space" } end
        end
    end
    return nil
end

-- The second press of an app's hotkey hides the app and returns you to the
-- app you were in before it on the same screen. Left to itself, macOS
-- activates an app of its own choosing when the frontmost app hides:
-- hyper+x, hyper+k, hyper+k landed in Telegram rather than Emacs. So the
-- return target (screenReturnTarget, above) is brought forward first, and
-- the app is hidden only once the target has activated (or after a second,
-- if it never does): hiding the app while it is still frontmost would let
-- macOS choose again. With no target the app is simply hidden, as before.
--
-- appHidePending is the hide waiting for its target; the activation watcher
-- below finishes it. Global, like appSwitchPending.
appHidePending = nil

-- `why' is nil when the return target activated, else why the hide went
-- ahead without that.
local function appHideFinish(why)
    local p = appHidePending
    if not p then return end
    appHidePending = nil
    hsCancel(p.timer)
    pcall(function() p.app:hide() end)
    print(string.format("appHotkey: %s: hidden %.1f ms after the handler started, %s",
                        p.name, appSwitchMs(p.t0, hs.timer.absoluteTime()),
                        why and (why .. "; " .. p.backName .. " was the return target")
                            or ("once " .. p.backName .. " had activated")))
end

local function appHideReturning(app, t0, hyperNote)
    appHideFinish("superseded by another hide")

    local name = app:name() or "?"
    local tq = hs.timer.absoluteTime()
    -- The screen being left is the one with the app's own front window, read
    -- from the window list the choice then reuses.
    local screen, stack = nil, nil
    if screenReturnPolicy() == "screen" then
        stack = Screens.windowStack()
        screen = Screens.windowScreenOf(app:pid(), stack) or Screens.focusedScreen()
    end
    local target = screenReturnTarget(screen, app:pid(), nil, nil, stack)
    local queryMs = appSwitchMs(tq, hs.timer.absoluteTime())
    local back = target and target.app
    if not back then
        app:hide()
        print(string.format("appHotkey: %s: hidden, no app to return to (handler %.1f ms%s)", name,
                            appSwitchMs(t0, hs.timer.absoluteTime()), hyperNote))
        return
    end

    local pending = { app = app, name = name, backPid = back:pid(), backName = back:name() or "?", t0 = t0 }
    appHidePending = pending
    pending.timer = hsAfter(1, function()
        if appHidePending == pending then appHideFinish("no activation within 1 s") end
    end)

    screenReturnFocus(target, "appHotkey")
    print(string.format("appHotkey: %s: returning to %s, %s%s (handler %.1f ms, %.1f of it choosing%s)", name,
                        pending.backName, target.why, target.window and ", its window here" or "",
                        appSwitchMs(t0, hs.timer.absoluteTime()), queryMs, hyperNote))
end

appHideWatcher = hs.application.watcher.new(function(_, event, app)
    local p = appHidePending
    if not p or event ~= hs.application.watcher.activated or not app then return end
    if app:pid() ~= p.backPid then return end
    appHideFinish()
end)
appHideWatcher:start()

local function toggleFocusApp(app)
    appCancelHyperFocusRestore()
    local t0 = hs.timer.absoluteTime()
    local hyperNote = appSwitchHyperNote(t0)

    if app:isFrontmost() then
        appHideReturning(app, t0, hyperNote)
        return
    end

    appCheckFloatingOnActivation(app, "appHotkey")
    appBringForward(app)
    local pending = { pid = app:pid(), name = app:name() or "?", t0 = t0,
                      handlerMs = appSwitchMs(t0, hs.timer.absoluteTime()), hyperNote = hyperNote }
    appSwitchPending = pending
    hsAfter(1, function()
        if appSwitchPending ~= pending then return end
        appSwitchPending = nil
        print(string.format("appHotkey: %s: no activation within 1 s (handler %.1f ms%s)",
                            pending.name, pending.handlerMs, pending.hyperNote))
    end)
end

function toggleFocus(appName)
    local app = getApp(appName)
    if app then
        toggleFocusApp(app)
    end
end

--- The first app of an ordered candidate list that is running and has a
--- window, else the first that is running at all. hear's background mpv, on
--- scion (mpv 0.41, 2026-10-31), sometimes runs as a regular app with no
--- window, and hyper+m kept switching to it instead of moving on to Paseo.
--- A fullscreen window in another Space can be absent from allWindows()
--- even while focusedWindow() and mainWindow() find it, so check those first.
--- Even those miss it now and then: on 2026-11-09 hyper+k went to a
--- windowless Preview over a sioyek fullscreen in another Space, whose
--- window the same checks found every time a minute later. Hence the
--- fallback is the first running candidate, not the last.
local function appHasWindow(app)
    local ok, has = pcall(function()
        return app:focusedWindow() ~= nil or app:mainWindow() ~= nil
            or #app:allWindows() > 0
    end)
    return ok and has
end

function appHotkeyCandidate(appNames)
    local fallback, skipped = nil, nil
    for i = 1, #appNames do
        local app = getApp(appNames[i])
        if app then
            if appHasWindow(app) then
                if skipped then
                    print(string.format("appHotkey: skipped %s (running, no window found) for %s",
                                        table.concat(skipped, ", "), app:name() or appNames[i]))
                end
                return app
            end
            fallback = fallback or app
            skipped = skipped or {}
            skipped[#skipped + 1] = app:name() or appNames[i]
        end
    end
    if fallback then
        print(string.format("appHotkey: no candidate has a window (%s); using %s",
                            table.concat(skipped, ", "), fallback:name() or "?"))
    end
    return fallback
end

function appHotkey(o)
    -- Specialise once when the binding is registered so scalar hotkeys retain
    -- their direct path. Only an ordered candidate list pays for the search.
    local pressedfn
    if type(o.appName) == "table" then
        local appNames = o.appName
        pressedfn = function()
            local app = appHotkeyCandidate(appNames)
            if app then toggleFocusApp(app) end
        end
    else
        local appName = o.appName
        pressedfn = function()
            toggleFocus(appName)
        end
    end

    hyper_bind_v2{
        key = o.key,
        mods = o.mods or {}, -- Use provided mods, or default to an empty table
        pressedfn = pressedfn
    }
end
-- function appHotkey(o)
--     function h_appHotkey()
--         toggleFocus(o.appName)
--         -- use `sleep 2 ; reval-copy frontapp-get ; fsay hi` to get this
--     end

--     mods = o.modifiers
--     -- If mods == "hyper", use =hyper_bind_v1=:
--     if mods == "hyper" or mods == hyper or not mods then
--         hyper_bind_v1(o.key, h_appHotkey)
--     else
--         -- hs.hotkey.bind(mods, o.key, h_appHotkey)
--         hs.alert("impossible 8170")
--     end
-- end
-- @upstreamBug https://github.com/Hammerspoon/hammerspoon/issues/2879 hs.hotkey.bind cannot bind punctuation keys such as /

-- hyper+d: dismiss every notification, in-process over Accessibility, so it
-- works while BrishGarden is down. See core/notif-dismiss.lua.
hyper_bind_v1("d", function() notifDismissAll() end)
