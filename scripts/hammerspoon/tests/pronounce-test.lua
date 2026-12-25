-- Run from scripts: lua hammerspoon/tests/pronounce-test.lua
local function harness()
    local h = { tasks = {}, bands = {}, board = { text = "OLD" }, count = 1, now = 0 }
    local function timer(fn) local t = { fn = fn }; function t:stop() self.stopped = true end; h.timer = t; return t end
    local ax = { setTimeout = function() end }
    function ax:attributeValue(key)
        if key == "AXFocusedUIElement" then return self end
        if key == "AXSubrole" then return h.subrole end
        return h.axText
    end
    h.env = setmetatable({
        nightdir = "/n", hyper_exit = function() end,
        hyper_bind_v2 = function(o) h.key = o.key; h.press = o.pressedfn end,
        alert_gateway = function(msg) h.bands[#h.bands + 1] = msg end,
        hs = {
            application = { frontmostApplication = function() return {} end },
            axuielement = { applicationElement = function() return ax end },
            eventtap = {
                keyStroke = function() h.keys = (h.keys or 0) + 1; if h.selection then h.board = { text = h.selection }; h.count = h.count + 1 end end,
            },
            pasteboard = {
                readAllData = function() return h.board end, changeCount = function() return h.count end,
                getContents = function() return h.board.text end, writeAllData = function(d) h.board = d end,
                clearContents = function() h.board = {} end,
            },
            timer = { secondsSinceEpoch = function() return h.now end, doEvery = function(_, fn) return timer(fn) end },
            task = { new = function(bin, cb, args)
                local t = { args = args, cb = cb }
                function t:setInput(s) self.input = s end
                function t:start() h.tasks[#h.tasks + 1] = self; return self end
                function t:terminate() self.killed = true end
                return t
            end },
        },
    }, { __index = _G })
    assert(loadfile("hammerspoon/core/pronounce.lua", "t", h.env))()
    return h
end

-- Accessibility: spoken without touching the clipboard; same text again stops.
local h = harness()
h.axText = "Guten Tag"
h.press()
assert(h.key == "r" and #h.tasks == 1 and h.tasks[1].input == "Guten Tag" and not h.keys)
assert(h.tasks[1].args[4] == "de-DE" and h.tasks[1].args[5] == "" and h.tasks[1].args[6] == "0.1")
h.press()
assert(h.tasks[1].killed and #h.tasks == 1, "a second press stops")
h.tasks[1].cb(15, "", "terminated")
assert(#h.bands == 0, "a stopped task reports nothing")
h.press(); h.axText = "Tschüss"; h.press()
assert(h.tasks[2].killed and h.tasks[3].input == "Tschüss", "another selection replaces the first")

-- Finishing clears the state, so the same text can be heard again. One hint only.
h.tasks[3].cb(0, "com.apple.voice.compact.de-DE.Anna\n", "")
h.press(); h.tasks[4].cb(0, "com.apple.voice.compact.de-DE.Anna\n", "")
assert(#h.tasks == 4 and #h.bands == 1 and h.bands[1]:find("No Siri voice", 1, true))
h.press(); h.tasks[5].cb(1, "", "boom\nmore")
assert(h.bands[2] == "Pronounce failed: boom")

-- Copy fallback restores the clipboard.
h = harness()
h.selection = "Brötchen"
h.press(); h.press()
assert(h.keys == 1, "a press while copying is ignored")
h.timer.fn()
assert(h.tasks[1].input == "Brötchen" and h.board.text == "OLD" and h.timer.stopped)
h.tasks[1].cb(0, "com.apple.siri.natural.X\n", "")
assert(#h.bands == 0)

-- Nothing selected any more: repeat the last text; while it speaks, stop.
h.selection = nil
h.env.hs.eventtap.keyStroke = function() end
h.press(); h.now = 1; h.timer.fn()
assert(#h.tasks == 2 and h.tasks[2].input == "Brötchen", "repeats")
h.press(); h.now = 2; h.timer.fn()
assert(#h.tasks == 2 and h.tasks[2].killed and #h.bands == 0, "stops")

-- Nothing selected, and a password field.
h = harness()
h.press(); h.timer.fn()
assert(not h.timer.stopped)
h.now = 1; h.timer.fn()
assert(#h.tasks == 0 and h.board.text == "OLD" and h.bands[1]:find("nothing is selected", 1, true))
h.subrole = "AXSecureTextField"; h.axText = "hunter2"; h.keys = nil; h.press()
assert(not h.keys and #h.tasks == 0 and h.bands[2]:find("password", 1, true))
print("ok")
