--- * Release a stuck Secure Input
--- Chromium turns Secure Input on for a focused password field and forgets to
--- turn it off when the field goes away while focused: the page navigates, or an
--- embedded web view closes. It then stays on until a text field gets focus, and
--- meanwhile hyper and every event tap are crippled. Only the app that turned it
--- on can turn it off, which Chromium does when it stops being the active app. So
--- this makes another app active for about 10 ms. A web view that is still open
--- turns it on again when the app returns; there, focus has to visit the
--- forgotten field once and leave it properly.
--- Chromium 158 also keeps it on when the user leaves the app with the field
--- focused, and hyper is then broken in every other app. macOS does not say who
--- holds it: ioreg's kCGSSessionSecureInputPID is the app that was in front when
--- it came on. Hyper finds the browser itself and brings it forward for a moment.
--- See the "Releasing a stuck Secure Input" section of docs/hammerspoon.md.

secureInputReleaseEnabled = true

--- Always running, and has no window, so activating it shows nothing and cannot
--- switch Spaces. It is in recentAppsTransient. Hammerspoon cannot stand in for
--- it: macOS ignores an app that activates itself from the background.
local kDecoy = "com.apple.controlcenter"
local kCheckSeconds = 1
local kAxTimeoutSeconds = 0.15
local kGiveUpSeconds = 0.1 -- a release takes about 10 ms
local kFrontSeconds = 0.6
local kSettleSeconds = 0.3
local kMaxFields = 4
local kReturnSeconds = 0.08 -- for an app to notice that it is active again
local kLeaveSeconds = 0.02 -- a page gives up Secure Input within about 6 ms

--- seen: Chromium apps that were in front with Secure Input on, by pid. Emptied
--- once it is off.
local state = { chromium = {}, seen = {} }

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
function secureInputRelease(app, done)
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
        if done then done() end
    end)
    return true
end

local function bounded(e)
    if e then e:setTimeout(kAxTimeoutSeconds) end
    return e
end

--- The web page around e, or with `outermost` the one around all others.
local function pageOf(e, outermost)
    local page
    for _ = 1, 80 do
        local role = e:attributeValue("AXRole")
        if role == "AXWebArea" then
            page = e
            if not outermost then break end
        end
        e = bounded(e:attributeValue("AXParent"))
        if not e or role == "AXWindow" then break end
    end
    return page
end

--- The password fields of the front window's page and everything embedded in it,
--- as { field, page }, embedded ones first. Chromium searches its own tree, which
--- takes a few milliseconds where walking it from here could take seconds.
local function passwordFields(focused)
    local top = pageOf(focused, true)
    local found = top and top:parameterizedAttributeValue("AXUIElementsForSearchPredicate", {
        AXSearchKey = "AXTextFieldSearchKey", AXDirection = "AXDirectionNext",
        AXResultsLimit = 100, AXImmediateDescendantsOnly = false }) or {}
    local embedded, own = {}, {}
    for _, e in ipairs(found) do
        if bounded(e):attributeValue("AXSubrole") == "AXSecureTextField" then
            local page = pageOf(e)
            if page then table.insert(page == top and own or embedded, { field = e, page = page }) end
        end
    end
    return table.move(own, 1, #own, #embedded + 1, embedded)
end

--- Focuses each password field and then its page until Secure Input is off, and
--- puts focus back. done() is always called.
function secureInputVisitFields(app, done)
    local ok, focused, fields = pcall(function()
        local e = bounded(bounded(hs.axuielement.applicationElement(app)):attributeValue("AXFocusedUIElement"))
        return e, passwordFields(e)
    end)
    if not ok or #fields == 0 then return done() end
    local pid, visited = app:pid(), 0
    local function here()
        local front = hs.application.frontmostApplication()
        return front and front:pid() == pid
    end
    local function focus(e) pcall(function() e:setAttributeValue("AXFocused", true) end) end
    local function visit(i)
        local f = fields[i]
        if not here() then return done() end
        if not f or i > kMaxFields or not hs.eventtap.isSecureInputEnabled() then
            focus(focused)
            print(("secureInput: %s: visited %d password field(s)"):format(app:bundleID() or pid, visited))
            return done()
        end
        visited = i
        focus(f.field)
        state.visit = hs.timer.doAfter(kLeaveSeconds, function()
            focus(f.page)
            state.visit = hs.timer.doAfter(kLeaveSeconds, function() visit(i + 1) end)
        end)
    end
    visit(1)
end

--- Chromium apps in the background that may hold Secure Input: those with a
--- password field focused, then those seen in front with it on.
local function backgroundHolders(front)
    local certain, possible = {}, {}
    for _, app in ipairs(hs.application.runningApplications()) do
        local pid = app:pid()
        if pid ~= front:pid() and app:kind() == 1 and isChromium(app) then
            if focusKind(app) == "password" then
                certain[#certain + 1] = app
            elseif state.seen[pid] then
                possible[#possible + 1] = app
            end
        end
    end
    return table.move(possible, 1, #possible, #certain + 1, certain)
end

--- Calls done(reached) once `app` is in front, or not in time.
local function bringForward(app, done)
    local pid, start = app:pid(), hs.timer.absoluteTime()
    app:_bringtofront(false)
    state.front = hs.timer.doEvery(0.005, function()
        local front = hs.application.frontmostApplication()
        local reached = front and front:pid() == pid
        if not reached and (hs.timer.absoluteTime() - start) / 1e9 < kFrontSeconds then return end
        state.front:stop()
        state.front = nil
        done(reached)
    end)
end

--- Makes background browsers give Secure Input up, one after another, and returns
--- to `front`. In Chromium 158 that takes leaving the field and then activating
--- the app once more, so the browser shows for a moment. done() is always called.
function secureInputReleaseBackground(front, done)
    local holders = backgroundHolders(front)
    if #holders == 0 or state.visiting then return done() end
    state.visiting = true
    local ours = { [front:pid()] = true }
    -- A hide should not return to a browser that was only shown for this.
    local transient, marked = recentAppsTransient or {}, {}
    for _, app in ipairs(holders) do
        local id = app:bundleID()
        if id and not transient[id] then transient[id], marked[id] = true, true end
    end
    local function finish(user_left)
        state.visiting = nil
        print("secureInput: background browser: " .. (hs.eventtap.isSecureInputEnabled() and "NOT released" or "released"))
        state.unmark = hs.timer.doAfter(0.5, function() for id in pairs(marked) do transient[id] = nil end end)
        if user_left then return done() end
        bringForward(front, done)
    end
    local function visit(i)
        local app, now = holders[i], hs.application.frontmostApplication()
        if now and not ours[now:pid()] and now:bundleID() ~= kDecoy then return finish(true) end
        if not app or not hs.eventtap.isSecureInputEnabled() then return finish() end
        ours[app:pid()] = true
        bringForward(app, function(reached)
            if not reached then return visit(i + 1) end
            pcall(function()
                local e = bounded(bounded(hs.axuielement.applicationElement(app)):attributeValue("AXFocusedUIElement"))
                local page = e:attributeValue("AXSubrole") == "AXSecureTextField" and pageOf(e)
                if page then page:setAttributeValue("AXFocused", true) end
            end)
            state.visit = hs.timer.doAfter(kLeaveSeconds, function()
                -- Leaves the app and activates it again.
                local started = secureInputRelease(app, function()
                    state.visit = hs.timer.doAfter(kReturnSeconds, function()
                        state.seen[app:pid()] = nil
                        visit(i + 1)
                    end)
                end)
                if not started then visit(i + 1) end
            end)
        end)
    end
    visit(1)
end

--- Hyper mode was entered with Secure Input on, and has just moved focus out of
--- the field in `app`. done(released) is called once that is settled, unless
--- hyper is over by then.
function secureInputLeave(app, done)
    local function settled()
        if hyper_modality.entered_p then done(not hs.eventtap.isSecureInputEnabled()) end
    end
    local function on() return hs.eventtap.isSecureInputEnabled() end
    local function background()
        if not on() or not hyper_modality.entered_p then return settled() end
        secureInputReleaseBackground(app, settled)
    end
    state.leave = hs.timer.doAfter(kLeaveSeconds, function()
        if not hyper_modality.entered_p then return end
        if not on() or not app then return settled() end
        if not isChromium(app) then return background() end
        -- No field to leave, so it is stuck. The switch takes about 10 ms.
        local started = secureInputRelease(app, function()
            state.leave = hs.timer.doAfter(kLeaveSeconds, function()
                if not on() then return settled() end
                secureInputVisitFields(app, background)
            end)
        end)
        if not started then background() end
    end)
end

--- Runs every second, and asks no app anything while Secure Input is off.
function secureInputCheck()
    if not secureInputReleaseEnabled then return end
    if not hs.eventtap.isSecureInputEnabled() then
        state.suspect, state.tried = nil, nil
        if next(state.seen) then state.seen = {} end
        return
    end
    local app = hs.application.frontmostApplication()
    local pid = app and app:pid()
    local kind = pid and isChromium(app) and focusKind(app)
    if kind and not state.visiting then state.seen[pid] = true end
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
    -- A browser in the background holds it. Showing that is for hyper to do.
    for _, other in ipairs(backgroundHolders(app)) do
        if focusKind(other) == "password" then return end
    end
    -- Not under the user's fingers: a key pressed during the switch would be lost.
    if hyper_modality.entered_p or next(hs.mouse.getButtons()) or hs.host.idleTime() < 0.5 then return end
    state.suspect, state.tried = nil, pid
    secureInputRelease(app, function()
        state.settle = hs.timer.doAfter(kSettleSeconds, function()
            local function settled()
                -- state.tried stays set if nothing helped.
                if not hs.eventtap.isSecureInputEnabled() then state.tried = nil end
            end
            -- On again: a web view has not noticed that its field lost focus.
            if hs.eventtap.isSecureInputEnabled() and focusKind(app) == "other" and not hyper_modality.entered_p then
                secureInputVisitFields(app, settled)
            else
                settled()
            end
        end)
    end)
end

secureInputTimer = hs.timer.doEvery(kCheckSeconds, function() secureInputCheck() end)
--- @end
