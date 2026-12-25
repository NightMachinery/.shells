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
    local el = { setTimeout = function() end }
    function el:attributeValue(k)
        if k == "AXFocusedUIElement" then return h.kind and self end
        if k == "AXSubrole" then return h.subrole end
        return h.kind
    end
    h.hyper = { entered_p = false }
    h.env = setmetatable({ hyper_modality = h.hyper, print = function(s) h.said = s end, hs = {
        application = { frontmostApplication = function() return h.front end, get = function() return decoy end },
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
h = harness(); h.check(2); h.poll.fn(); h.on = true; h.settle(); h.check(5); assert(#h.activated == 2)
h.subrole = "AXSecureTextField"; h.check(); h.subrole = nil; h.check(2); assert(#h.activated == 3)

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
print("ok")
