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
--- If the browser has switched to another tab since, the hidden tab holds it, and
--- hyper has to show that tab too.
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

local kTabSeconds = 0.06 -- for a selected tab to take focus
local kSpaceSeconds = 1.5 -- for the switch to the browser's Space to finish
local kMaxTabs = 60

--- All but `chromium` are emptied once Secure Input is off.
--- seen: Chromium apps that were in front with it on, by pid.
--- holds: the { field, window, tab } last seen with a password field focused, by pid.
--- searched: tabs that did not have it. exhausted: neither did any other.
local state = { chromium = {}, seen = {}, holds = {}, searched = {} }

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

local function bounded(e)
    if e then e:setTimeout(kAxTimeoutSeconds) end
    return e
end

--- What has focus in the app: "password", "other", or nil if it does not say; and
--- the element if it is a text field. Chromium goes on treating a password field
--- as one after the page's "show password" has turned it into a plain one.
local function focusKind(app)
    local ok, kind, field = pcall(function()
        local ax = hs.axuielement.applicationElement(app)
        ax:setTimeout(kAxTimeoutSeconds)
        local e = ax:attributeValue("AXFocusedUIElement")
        if not e then return nil end
        e:setTimeout(kAxTimeoutSeconds)
        if e:attributeValue("AXSubrole") == "AXSecureTextField" then return "password", e end
        local role = e:attributeValue("AXRole")
        return role and "other" or nil, role == "AXTextField" and e or nil
    end)
    if ok then return kind, field end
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

--- The tabs of a browser window, left to right, and the selected one. Does not
--- look inside pages, so an Electron app has none.
local function tabsOf(window)
    local queue, i = { window }, 1
    while queue[i] and i <= 400 do
        local e, tabs, selected = queue[i], {}, nil
        i = i + 1
        local role = bounded(e):attributeValue("AXRole")
        if role ~= "AXWebArea" then
            for _, child in ipairs(e:attributeValue("AXChildren") or {}) do
                queue[#queue + 1] = child
                if role == "AXTabGroup" and bounded(child):attributeValue("AXSubrole") == "AXTabButton" then
                    tabs[#tabs + 1] = child
                    local value = child:attributeValue("AXValue")
                    if value == true or value == 1 then selected = selected or child end
                end
            end
        end
        if #tabs > 0 then return tabs, selected end
    end
    return {}
end

--- Remembers where a password field has focus, so that hyper can go straight there.
local function remember(app, field)
    local pid = app:pid()
    if state.holds[pid] and state.holds[pid].field == field then return end
    pcall(function()
        local window = bounded(hs.axuielement.applicationElement(app)):attributeValue("AXFocusedWindow")
        local _, tab = tabsOf(window)
        state.holds[pid] = { field = field, window = window, tab = tab }
    end)
end

--- Chromium apps that may hold Secure Input, likely ones first. The unlikely ones
--- only have their tabs searched.
local function holders(front)
    local ranked = {}
    for _, app in ipairs(hs.application.runningApplications()) do
        if app:kind() == 1 and isChromium(app) then
            local pid, rank = app:pid(), nil
            local isFront = pid == front:pid()
            if state.holds[pid] then rank = 1
            elseif not isFront and focusKind(app) == "password" then rank = 2
            elseif isFront then rank = 3
            elseif state.seen[pid] then rank = 4
            else rank = 5 end
            ranked[#ranked + 1] = { app = app, rank = rank, front = isFront, order = #ranked }
        end
    end
    table.sort(ranked, function(x, y) return x.rank < y.rank or x.rank == y.rank and x.order < y.order end)
    return ranked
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

--- Makes browsers give Secure Input up, one after another, and returns to `front`.
--- In Chromium 158 that takes leaving the field and then activating the app once
--- more, and with the field in a hidden tab, selecting that tab first. So the
--- browser shows for a moment. done() is always called.
function secureInputReleaseBrowsers(front, done)
    if state.visiting then return done() end
    local list = holders(front)
    if #list == 0 then return done() end
    state.visiting = true
    local ours, restore, over = { [front:pid()] = true }, {}, nil
    -- A hide should not return to a browser that was only shown for this.
    local transient, marked = recentAppsTransient or {}, {}
    for _, item in ipairs(list) do
        local id = item.app:bundleID()
        if id and not item.front and not transient[id] then transient[id], marked[id] = true, true end
    end
    local function on() return hs.eventtap.isSecureInputEnabled() end
    local function away()
        local now = hs.application.frontmostApplication()
        return now and not ours[now:pid()] and now:bundleID() ~= kDecoy
    end
    -- Hyper is over and there was input since: that belongs in the user's app.
    local function interrupted()
        if hyper_modality.entered_p then over = nil return false end
        local now = hs.timer.absoluteTime() / 1e9
        over = over or now
        return hs.host.idleTime() < now - over - 0.05
    end
    local function finish(complete)
        for i = #restore, 1, -1 do pcall(restore[i]) end
        if complete and on() then state.exhausted, state.searched = true, {} end
        print(("secureInput: browsers: %s"):format(not on() and "released" or complete and "NOT released" or "interrupted"))
        state.unmark = hs.timer.doAfter(0.5, function() for id in pairs(marked) do transient[id] = nil end end)
        state.visiting = nil
        if away() then return done() end
        bringForward(front, done)
    end
    -- An error must not leave the user in the browser.
    local function safely(fn, ...)
        local ok, err = pcall(fn, ...)
        if not ok then
            print("secureInput: " .. tostring(err))
            finish(false)
        end
    end
    local function after(seconds, fn)
        state.visit = hs.timer.doAfter(seconds, function() safely(fn) end)
    end
    local function stop()
        if not on() then finish(true) return true end
        if away() or interrupted() then finish(false) return true end
        return false
    end
    -- macOS lists an app's windows only on the Space that shows, so not before the
    -- switch there is over.
    local function whenWindowsShow(app, next)
        local ax, start = bounded(hs.axuielement.applicationElement(app)), hs.timer.absoluteTime()
        local function look()
            if #(ax:attributeValue("AXWindows") or {}) > 0 then return next() end
            if (hs.timer.absoluteTime() - start) / 1e9 > kSpaceSeconds then return next() end
            if stop() then return end
            after(0.03, look)
        end
        look()
    end
    -- Leaves the field that has focus, leaves the app, and activates it again.
    local function free(app, next)
        local _, field = focusKind(app)
        local page = field and pageOf(field)
        if page then page:setAttributeValue("AXFocused", true) end
        after(kLeaveSeconds, function()
            if not on() then return next() end
            if not secureInputRelease(app, function() after(kReturnSeconds, next) end) then next() end
        end)
    end
    local function tabsToTry(app)
        local ax, hold, jobs = bounded(hs.axuielement.applicationElement(app)), state.holds[app:pid()], {}
        local windows = ax:attributeValue("AXWindows") or {}
        if hold and hold.window then
            for i, w in ipairs(windows) do if w == hold.window then table.remove(windows, i) break end end
            table.insert(windows, 1, hold.window)
        end
        local current = ax:attributeValue("AXFocusedWindow")
        for _, window in ipairs(windows) do
            local ok, tabs, selected = pcall(tabsOf, window)
            if ok and (#tabs > 1 or #tabs == 1 and window ~= current) then
                for _, tab in ipairs(tabs) do
                    local job = { window = window, tab = tab, selected = selected }
                    if hold and tab == hold.tab then table.insert(jobs, 1, job)
                    -- The selected tab of the front window has been dealt with.
                    elseif tab ~= selected or window ~= current then jobs[#jobs + 1] = job end
                end
            end
        end
        return jobs, current
    end
    local function searchTabs(app, next)
        local jobs, shown = tabsToTry(app)
        local current, touched = shown, {}
        if current and #jobs > 0 then
            restore[#restore + 1] = function() if shown ~= current then current:performAction("AXRaise") end end
        end
        local function try(i)
            if stop() then return end
            local job = jobs[i]
            if not job or i > kMaxTabs then return next() end
            for _, tab in ipairs(state.searched) do if tab == job.tab then return try(i + 1) end end
            if job.window ~= shown then
                job.window:setAttributeValue("AXMain", true)
                job.window:performAction("AXRaise")
                shown = job.window
            end
            if job.selected and not touched[job.selected] then
                touched[job.selected] = true
                restore[#restore + 1] = function() job.selected:performAction("AXPress") end
            end
            job.tab:performAction("AXPress")
            after(kTabSeconds, function()
                local function checked()
                    if on() then state.searched[#state.searched + 1] = job.tab end
                    try(i + 1)
                end
                local _, field = focusKind(app)
                if on() and field and pageOf(field) then return free(app, checked) end
                checked()
            end)
        end
        try(1)
    end
    local function visit(i)
        if stop() then return end
        local item = list[i]
        if not item then return finish(true) end
        local app, pid = item.app, item.app:pid()
        local function nextApp() visit(i + 1) end
        if item.rank == 5 and state.exhausted then return nextApp() end
        -- Without tabs there is nothing to search. Without windows there may be, on another Space.
        if item.rank == 5 and #tabsToTry(app) == 0
            and #(bounded(hs.axuielement.applicationElement(app)):attributeValue("AXWindows") or {}) > 0 then return nextApp() end
        ours[pid] = true
        local function search()
            if state.exhausted then return nextApp() end
            searchTabs(app, nextApp)
        end
        if item.front then return search() end
        bringForward(app, function(reached)
            safely(function()
                if not reached then return nextApp() end
                whenWindowsShow(app, function()
                    -- Straight to the tab if it is known and not the one that shows.
                    if state.holds[pid] and state.holds[pid].tab and focusKind(app) ~= "password" then return search() end
                    if item.rank == 5 then return search() end
                    free(app, function() if not stop() then search() end end)
                end)
            end)
        end)
    end
    safely(visit, 1)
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
        secureInputReleaseBrowsers(app, settled)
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
        if not state.visiting then
            state.seen, state.holds, state.searched, state.exhausted = {}, {}, {}, nil
        end
        return
    end
    local app = hs.application.frontmostApplication()
    local pid = app and app:pid()
    if state.visiting then return end
    local kind, field
    if pid and isChromium(app) then kind, field = focusKind(app) end
    if kind then state.seen[pid] = true end
    if kind == "password" then
        remember(app, field)
        state.tried, state.exhausted = nil, nil
    end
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
    for _, item in ipairs(holders(app)) do
        if not item.front and item.rank <= 2 then return end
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
