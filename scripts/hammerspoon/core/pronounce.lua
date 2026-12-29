--- * Pronounce the selection: hyper+r
--- Reads the selected text aloud in pronounceLanguage. Pressing it again on the
--- same selection stops; on another selection, it moves on to that. With nothing
--- selected, it stops, or repeats the last text.
--- See the "Pronouncing the selection" section of docs/hammerspoon.md.

--- ** Settings
pronounceLanguage = "de-DE"
--- A voice identifier, or nil for the best installed voice of the language.
pronounceVoice = nil
--- 0 to 1; the normal speed is 0.5. The scale is flat: 0.1 takes about 1.5 times
--- as long as 0.5, and 0 about 1.8 times. nil is slow: 0.1, or 0 with a natural
--- Siri voice, which speaks faster than the others.
pronounceRate = nil
pronounceVolume = nil

local kAlertId = "pronounce"
local kCopyTimeoutSeconds = 0.5
local kAxTimeoutSeconds = 0.3

local state = { run = 0 }

local function band(msg, color)
    alert_gateway(msg, { id = kAlertId, seconds = 4, color = color or "warn" })
end

--- ** Speaking
function pronounceStop()
    state.run = state.run + 1 -- callbacks of the old task compare this
    if state.poll then state.poll:stop(); state.poll = nil end
    local task = state.task
    state.task, state.text = nil, nil
    if task then pcall(function() task:terminate() end) end
end

function pronounceText(text)
    pronounceStop()
    local run = state.run
    local function arg(v) return v and tostring(v) or "" end
    local task = hs.task.new("/usr/bin/osascript", function(code, out, err)
        if state.run ~= run then return end
        state.task, state.text = nil, nil
        local voice = (out or ""):gsub("%s+$", "")
        if code ~= 0 then
            band("Pronounce failed: " .. ((err or ""):match("[^\n]+") or code), "crit")
        elseif not voice:lower():find("siri", 1, true) and not pronounceVoice and not state.hinted then
            state.hinted = true -- once per load is enough
            band("No Siri voice for " .. pronounceLanguage .. "; used " .. voice)
        end
    end, { "-l", "JavaScript", nightdir .. "/hammerspoon/bin/pronounce.js",
           pronounceLanguage, arg(pronounceVoice), arg(pronounceRate), arg(pronounceVolume) })
    if not task then band("Pronounce: cannot run osascript", "crit"); return end
    task:setInput(text)
    state.task, state.text, state.last = task, text, text
    if not task:start() then
        pronounceStop()
        band("Pronounce: cannot start osascript", "crit")
    end
end

--- ** Reading the selection
--- Returns the text, or nil and whether a password field has focus.
local function selectionViaAx()
    local ok, text, secret = pcall(function()
        local app = hs.axuielement.applicationElement(hs.application.frontmostApplication())
        app:setTimeout(kAxTimeoutSeconds)
        local element = app:attributeValue("AXFocusedUIElement")
        element:setTimeout(kAxTimeoutSeconds)
        if element:attributeValue("AXSubrole") == "AXSecureTextField" then return nil, true end
        return element:attributeValue("AXSelectedText")
    end)
    if not ok then return nil end
    if type(text) == "string" and text:find("%S") then return text end
    return nil, secret
end

--- Browsers, Electron apps and terminals often do not report a selection, but
--- all of them can copy it. The clipboard is put back as it was.
local function selectionViaCopy(callback)
    local saved = hs.pasteboard.readAllData()
    local count = hs.pasteboard.changeCount()
    local deadline = hs.timer.secondsSinceEpoch() + kCopyTimeoutSeconds
    hs.eventtap.keyStroke({ "cmd" }, "c", 0)
    state.poll = hs.timer.doEvery(0.02, function()
        local copied = hs.pasteboard.changeCount() ~= count
        if not copied and hs.timer.secondsSinceEpoch() < deadline then return end
        state.poll:stop()
        state.poll = nil
        local text
        if copied then
            text = hs.pasteboard.getContents()
            if saved and next(saved) then
                hs.pasteboard.writeAllData(saved)
            else
                hs.pasteboard.clearContents()
            end
        end
        callback(text and text:find("%S") and text or nil)
    end)
end

function pronounceSelection()
    if state.poll then return end -- still copying for the previous press
    hyper_exit()

    local speaking = state.text
    pronounceStop()
    local function speak(text)
        if speaking and (not text or text == speaking) then return end -- stopped above
        text = text or state.last
        if text then
            pronounceText(text)
        else
            band("Pronounce: nothing is selected")
        end
    end
    -- Not hs.eventtap.isSecureInputEnabled(): apps leave that on by accident.
    local text, secret = selectionViaAx()
    if text then
        speak(text)
    elseif secret then
        band("Pronounce: a password field has focus")
    else
        selectionViaCopy(speak)
    end
end

hyper_bind_v2{ key = "r", pressedfn = pronounceSelection }
--- @end
