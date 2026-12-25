--- * Release a stuck Secure Input
--- Chromium turns Secure Input on for a focused password field and forgets to
--- turn it off when the field goes away while focused: the page navigates, or an
--- embedded web view closes. It then stays on until a text field gets focus, and
--- meanwhile hyper and every event tap are crippled. Only the app that turned it
--- on can turn it off, which Chromium does when it stops being the active app. So
--- this makes another app active for about 10 ms.
--- See the "Releasing a stuck Secure Input" section of docs/hammerspoon.md.

secureInputReleaseEnabled = true

--- Always running, and has no window, so activating it shows nothing and cannot
--- switch Spaces. It is in recentAppsTransient. Hammerspoon cannot stand in for
--- it: macOS ignores an app that activates itself from the background.
local kDecoy = "com.apple.controlcenter"
local kCheckSeconds = 1
local kAxTimeoutSeconds = 0.15
local kGiveUpSeconds = 0.2
local kSettleSeconds = 0.3
local kLeaveSeconds = 0.02 -- a page gives up Secure Input within about 6 ms

local state = { chromium = {} }

--- Other apps, such as terminals, may hold Secure Input on purpose.
local function isChromium(app)
    local path = app:path()
    if not path then return false end
    if state.chromium[path] == nil then
        local found = false
        pcall(function()
            for name in hs.fs.dir(path .. "/Contents/Frameworks") do
                -- "Electron Framework", "Google Chrome Framework", "Brave Browser Framework"
                if name:find(" Framework.framework", 1, true) then found = true end
            end
        end)
        state.chromium[path] = found
    end
    return state.chromium[path]
end

--- What has focus in the app: "password", "other", or nil if it does not say.
local function focusKind(app)
    local ok, kind = pcall(function()
        local ax = hs.axuielement.applicationElement(app)
        ax:setTimeout(kAxTimeoutSeconds)
        local e = ax:attributeValue("AXFocusedUIElement")
        if not e then return nil end
        e:setTimeout(kAxTimeoutSeconds)
        if e:attributeValue("AXSubrole") == "AXSecureTextField" then return "password" end
        return e:attributeValue("AXRole") and "other" or nil
    end)
    return ok and kind or nil
end

--- Makes the decoy active until Secure Input is off, then gives focus back.
function secureInputRelease(app)
    local decoy = hs.application.get(kDecoy)
    if not decoy or state.poll then return false end
    local pid, start = app:pid(), hs.timer.absoluteTime()
    decoy:_bringtofront(false)
    state.poll = hs.timer.doEvery(0.004, function()
        local seconds = (hs.timer.absoluteTime() - start) / 1e9
        local released = not hs.eventtap.isSecureInputEnabled()
        if not released and seconds < kGiveUpSeconds then return end
        state.poll:stop()
        state.poll = nil
        -- Unless the user went elsewhere in the meantime.
        local front = hs.application.frontmostApplication()
        if not front or front:pid() == pid or front:bundleID() == kDecoy then app:_bringtofront(false) end
        print(("secureInput: %s: %s after %.0f ms"):format(app:bundleID() or pid,
            released and "released" or "NOT released", seconds * 1000))
        -- state.tried stays set if the app turned it on again on its return.
        state.settle = hs.timer.doAfter(kSettleSeconds, function()
            if not hs.eventtap.isSecureInputEnabled() then state.tried = nil end
        end)
    end)
    return true
end

--- Hyper mode was entered with Secure Input on, and has just moved focus out of
--- the field in `app`. done(released) is called once that is settled, unless
--- hyper is over by then.
function secureInputLeave(app, done)
    local function settled()
        if hyper_modality.entered_p then done(not hs.eventtap.isSecureInputEnabled()) end
    end
    state.leave = hs.timer.doAfter(kLeaveSeconds, function()
        if not hyper_modality.entered_p then return end
        if not hs.eventtap.isSecureInputEnabled() or not app or not isChromium(app) then return settled() end
        -- No field to leave, so it is stuck. The switch takes about 10 ms.
        secureInputRelease(app)
        state.leave = hs.timer.doAfter(2 * kLeaveSeconds, settled)
    end)
end

--- Runs every second, and asks no app anything while Secure Input is off.
function secureInputCheck()
    if not secureInputReleaseEnabled then return end
    if not hs.eventtap.isSecureInputEnabled() then
        state.suspect, state.tried = nil, nil
        return
    end
    local app = hs.application.frontmostApplication()
    local pid = app and app:pid()
    local kind = pid and isChromium(app) and focusKind(app)
    if kind == "password" then state.tried = nil end
    -- Once per episode: if it did not help, it is not going to.
    if kind ~= "other" or state.tried == pid then
        state.suspect = nil
        return
    end
    -- Twice in a row, so that focus on its way to a password field is left alone.
    if state.suspect ~= pid then
        state.suspect = pid
        return
    end
    -- Not under the user's fingers: a key pressed during the switch would be lost.
    if hyper_modality.entered_p or next(hs.mouse.getButtons()) or hs.host.idleTime() < 0.5 then return end
    state.suspect, state.tried = nil, pid
    secureInputRelease(app)
end

secureInputTimer = hs.timer.doEvery(kCheckSeconds, function() secureInputCheck() end)
--- @end
