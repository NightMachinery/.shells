-- Run from scripts: lua hammerspoon/tests/secure-input-test.lua
local function harness(o)
    local h = { on = true, idle = 5, now = 0, kind = "AXWebArea", framework = "Electron Framework.framework", activated = {} }
    for k, v in pairs(o or {}) do h[k] = v end
    local function appOf(name, pid)
        return { path = function() return "/A/" .. name end, pid = function() return pid end, bundleID = function() return name end,
            _bringtofront = function(self) h.activated[#h.activated + 1] = name; h.front = self
                if name == "com.apple.controlcenter" and not h.stubborn then h.on = false end end }
    end
    h.app, h.other = appOf("app", 1), appOf("other", 3)
    local decoy = appOf("com.apple.controlcenter", 2)
    h.front = h.app
    local function node(role, parent, subrole)
        local n = { setTimeout = function() end }
        function n:attributeValue(k) return ({ AXRole = role, AXParent = parent, AXSubrole = subrole })[k] end
        function n:setAttributeValue(_, v)
            h.focused[#h.focused + 1] = self.name
            if self.name == h.frees then h.on = false end
        end
        return n
    end
    h.focused = {}
    local el = node()
    el.name = "original"
    function el:attributeValue(k)
        if k == "AXFocusedUIElement" then return h.kind and self end
        if k == "AXSubrole" then return h.subrole end
        if k == "AXRole" then return h.kind end
    end
    local guest = node("AXWebArea", node("AXGroup", el)); guest.name = "guest page"
    local own = node("AXTextField", el, "AXSecureTextField"); own.name = "own field"
    local plain = node("AXTextField", guest); plain.name = "plain"
    local field = node("AXTextField", node("AXGroup", guest), "AXSecureTextField"); field.name = "guest field"
    function el:parameterizedAttributeValue() return h.fields and { own, plain, field } or {} end
    h.hyper = { entered_p = false }
    h.env = setmetatable({ hyper_modality = h.hyper, print = function(s) h.said = s end, hs = {
        application = { runningApplications = function() return {} end, frontmostApplication = function() return h.front end, get = function() return decoy end },
        axuielement = { applicationElement = function() return el end },
        eventtap = { isSecureInputEnabled = function() return h.on end },
        fs = { dir = function() local n = h.framework; return function() local r = n; n = nil; return r end end },
        host = { idleTime = function() return h.idle end }, mouse = { getButtons = function() return h.buttons or {} end },
        timer = { doAfter = function(_, fn) h.settle = fn end, absoluteTime = function() return h.now * 1e9 end,
            doEvery = function(s, fn) local t = { fn = fn, stop = function(self) self.stopped = true end }; if s < 0.1 then h.poll = t end; return t end },
    } }, { __index = _G })
    assert(loadfile("hammerspoon/core/secure-input.lua", "t", h.env))()
    function h.check(n) for _ = 1, n or 1 do h.env.secureInputCheck() end end
    return h
end

local h = harness()
h.check(); assert(#h.activated == 0, "one sighting is not enough")
h.check(); assert(h.activated[1] == "com.apple.controlcenter")
h.poll.fn(); assert(h.activated[2] == "app" and h.poll.stopped and h.said:find("released", 1, true))

for why, o in pairs{ ["off"] = { on = false }, ["a password field"] = { subrole = "AXSecureTextField" }, ["focus unknown"] = { kind = false },
    ["not Chromium"] = { framework = "Sparkle.framework" }, ["typing"] = { idle = 0.1 }, ["mouse down"] = { buttons = { left = true } } } do
    h = harness(o); h.check(5); assert(#h.activated == 0, "must not act: " .. why)
end
h = harness(); h.hyper.entered_p = true; h.check(5); assert(#h.activated == 0, "must not act during hyper")
h.hyper.entered_p = false; h.check(); assert(#h.activated == 1, "acts once hyper is released")

-- No help: give up after the time limit, return focus, and do not try again until it was off.
h = harness{ stubborn = true }
h.check(2); h.poll.fn(); assert(not h.poll.stopped)
h.now = 1; h.poll.fn(); assert(h.poll.stopped and h.activated[2] == "app" and h.said:find("NOT", 1, true))
h.check(5); assert(#h.activated == 2)
h.on = false; h.check(); h.on = true; h.check(2); assert(#h.activated == 3)

-- Stuck again right after a release, with no check in between that saw it off.
h = harness(); h.check(2); h.poll.fn(); h.settle(); h.on = true; h.check(2); assert(#h.activated == 3)
-- The app turns it on again on its return: no endless flicker, until a password field had focus.
h = harness(); h.check(2); h.poll.fn(); h.on = true; h.settle(); h.check(5); assert(#h.activated == 2 and #h.focused == 0)
h.subrole = "AXSecureTextField"; h.check(); h.subrole = nil; h.check(2); assert(#h.activated == 3)

-- A web view turned it on again: visit its field, then its page, then go back.
local function run() while h.settle do local fn = h.settle; h.settle = nil; fn() end end
h = harness{ fields = true, frees = "guest page" }
h.check(2); h.poll.fn(); h.on = true; run()
assert(table.concat(h.focused, ", ") == "guest field, guest page, original", table.concat(h.focused, ", "))
h.on = true; h.check(2); assert(#h.activated == 3, "a new episode is handled again")
-- Nothing helps: every field once, focus back, and no second try.
h = harness{ fields = true }
h.check(2); h.poll.fn(); h.on = true; run(); h.check(5)
assert(table.concat(h.focused, ", ") == "guest field, guest page, own field, original, original" and #h.activated == 2, table.concat(h.focused, ", "))
-- The user went to another app halfway: hands off.
h = harness{ fields = true }
h.check(2); h.poll.fn(); h.on = true; h.settle(); h.front = h.other; run()
assert(h.focused[#h.focused] ~= "original")
-- The same from hyper.
h = harness{ fields = true, frees = "guest page" }; h.hyper.entered_p = true
local helped; h.env.secureInputLeave(h.app, function(r) helped = r end)
h.settle(); h.poll.fn(); h.on = true; run()
assert(helped == true and h.focused[3] == "original")

-- Entering hyper: field left, stuck, not Chromium, and hyper over already.
local function leave(o, hyper)
    local h, got = harness(o)
    h.hyper.entered_p = hyper ~= false
    h.env.secureInputLeave(h.app, function(r) got = r end)
    h.settle(); if h.poll then h.poll.fn(); end
    local last = h.settle; if got == nil then last() end
    return got, h
end
local got, l = leave{ on = false }; assert(got == true and #l.activated == 0)
h = harness(); h.hyper.entered_p = true; got = nil
h.env.secureInputLeave(h.app, function(r) got = r end)
h.settle(); local settled = h.settle; assert(h.activated[1] == "com.apple.controlcenter" and got == nil)
h.poll.fn(); settled(); assert(got == true and h.activated[2] == "app")
got, l = leave{ framework = "Sparkle.framework" }; assert(got == false and #l.activated == 0)
got, l = leave({}, false); assert(got == nil and #l.activated == 0)

-- The user switched apps meanwhile: leave them there.
h = harness(); h.check(2); h.front = h.other; h.poll.fn(); assert(#h.activated == 1)

-- Chromium 158 in the background: hyper brings it forward, blurs the field,
-- leaves it, activates it again, and returns. Focus: the browser's, then ours.
local function background(o)
    local h = harness(o)
    h.hyper.entered_p = true
    local browser = { path = function() return "/A/browser" end, pid = function() return 9 end, kind = function() return 1 end,
        bundleID = function() return "browser" end }
    local activations = 0
    function browser:_bringtofront()
        h.activated[#h.activated + 1] = "browser"; h.front = self
        activations = h.blurred and activations + 1 or 1
        if activations == 2 and h.blurred and not h.hopeless then h.on = false end
    end
    local page = { setTimeout = function() end, attributeValue = function(_, k) return k == "AXRole" and "AXWebArea" or nil end,
        setAttributeValue = function() h.blurred = true end }
    local field = { setTimeout = function() end, attributeValue = function(_, k)
        return ({ AXRole = "AXTextField", AXSubrole = h.background_kind, AXParent = page })[k] end }
    -- o.tabs: a window with that many tabs. Tab o.holder has the field and must be
    -- selected for the blur to count.
    local window, strip, tabs = { setTimeout = function() end }, { setTimeout = function() end }, {}
    h.shown, h.pressed = h.tabs, {}
    for i = 1, h.tabs or 0 do
        tabs[i] = { setTimeout = function() end, performAction = function() h.shown = i; h.pressed[#h.pressed + 1] = i end,
            attributeValue = function(_, k) if k == "AXSubrole" then return "AXTabButton" elseif k == "AXValue" then return h.shown == i end end }
    end
    function strip:attributeValue(k) return ({ AXRole = "AXTabGroup", AXChildren = tabs })[k] end
    function window:attributeValue(k) return ({ AXRole = "AXWindow", AXChildren = { strip } })[k] end
    local plain = { setTimeout = function() end, attributeValue = function(_, k) return k == "AXRole" and "AXGroup" or nil end }
    local ax = { setTimeout = function() end, attributeValue = function(_, k)
        if k == "AXFocusedUIElement" then return (not h.tabs or h.shown == h.holder) and field or plain end
        if not h.tabs or h.front ~= h.browser and h.space or h.now < (h.space or 0) then return nil end
        return k == "AXWindows" and { window } or k == "AXFocusedWindow" and window or nil
    end }
    local mine = h.env.hs.axuielement.applicationElement
    h.env.hs.axuielement.applicationElement = function(a) return a == browser and ax or mine(a) end
    h.app.kind, h.other.kind = function() return 1 end, function() return 1 end
    h.env.hs.application.runningApplications = function() return { h.app, browser } end
    -- Drives the timers, oldest first, with the clock moving.
    local queue = {}
    h.env.hs.timer.doAfter = function(_, fn) queue[#queue + 1] = fn; return {} end
    h.env.hs.timer.doEvery = function(_, fn)
        local t = { stop = function(self) self.stopped = true end }
        local function tick() if not t.stopped then fn(); if not t.stopped then queue[#queue + 1] = tick end end end
        queue[#queue + 1] = tick
        return t
    end
    function h.drain() local n = 0; while queue[1] do n = n + 1; assert(n < 500, "never ends"); h.now = h.now + 0.02; table.remove(queue, 1)() end end
    h.browser = browser
    h.env.recentAppsTransient = {}
    return h
end
local password = "AXSecureTextField"
h = background{ stubborn = true, framework = "Sparkle.framework", background_kind = password }
h.env.hs.fs.dir = function(p) local n = p:find("browser") and "Brave Browser Framework.framework" or "Sparkle.framework"
    return function() local r = n; n = nil; return r end end
local result; h.env.secureInputLeave(h.app, function(r) result = r end); h.drain()
assert(next(h.env.recentAppsTransient) == nil, "the recent-apps mark is temporary")
assert(result == true and table.concat(h.activated, ", ") == "browser, com.apple.controlcenter, browser, app", table.concat(h.activated, ", "))
-- A browser without a password field and without other tabs: hands off.
h = background{ stubborn = true, background_kind = nil, tabs = 1 }
result = nil; h.env.secureInputLeave(h.app, function(r) result = r end); h.drain()
assert(result == false and not table.concat(h.activated, " "):find("browser"))
-- It does not help: one try, back to the app, still red.
h = background{ stubborn = true, hopeless = true, background_kind = password }
result = nil; h.env.secureInputLeave(h.app, function(r) result = r end); h.drain()
assert(result == false and h.activated[#h.activated] == "app")
-- A tab in the background browser holds it, not the one that shows (tab 5).
local function hidden(o)
    local h = background(o); h.stubborn, h.background_kind = true, password
    local got; h.env.secureInputLeave(h.app, function(r) got = r end); h.drain()
    return h, got
end
h, result = hidden{ tabs = 5, holder = 3 }
assert(result == true and table.concat(h.pressed, " ") == "1 2 3 5" and h.activated[#h.activated] == "app", table.concat(h.pressed, " "))
-- The browser is on another Space: its windows are listed only once that shows.
h, result = hidden{ tabs = 5, holder = 3, space = 0.7 }
assert(result == true and table.concat(h.pressed, " ") == "1 2 3 5", table.concat(h.pressed, " "))
-- Seen with its field focused before: straight to it.
h = background{ stubborn = true, tabs = 5, holder = 3, background_kind = password }
h.hyper.entered_p, h.shown, h.front = false, 3, h.browser; h.check()
h.shown, h.front, h.hyper.entered_p, h.activated = 5, h.app, true, {}
h.env.secureInputLeave(h.app, function(r) result = r end); h.drain()
assert(result == true and table.concat(h.pressed, " ") == "3 5", table.concat(h.pressed, " "))
-- No tab has it, so something else holds it: one search per episode, tab and app back.
h, result = hidden{ tabs = 4 }
assert(result == false and h.shown == 4 and h.activated[#h.activated] == "app")
local presses = #h.pressed; h.env.secureInputLeave(h.app, function() end); h.drain(); assert(#h.pressed == presses)
h.on = false; h.check(); h.on = true; h.env.secureInputLeave(h.app, function() end); h.drain(); assert(#h.pressed > presses)
-- The user goes elsewhere meanwhile: leave them there.
h = background{ stubborn = true, hopeless = true, background_kind = password }
h.env.secureInputLeave(h.app, function() end)
local bring = h.browser._bringtofront
function h.browser:_bringtofront() bring(self); h.front = h.other end
h.drain(); assert(h.activated[#h.activated] ~= "app" and h.front == h.other)
-- The once-a-second check never shows a background browser, and does not blame the front app.
h = background{ stubborn = true, background_kind = password }; h.hyper.entered_p = false
h.check(5); h.drain(); assert(#h.activated == 0)
print("ok")
