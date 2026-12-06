-- Per-browser controller, sharing chooser and submission behavior.
return function(browser)
local M={version="2.2.0",browser=browser,hotkeys={}}
local bundleID = browser.bundleID
local log = hs.logger.new("browser-shortcuts", "warning")

local function braveInFront()
    local app = hs.application.frontmostApplication()
    if app and app:bundleID() == bundleID then return app end
end

local function unavailable(message)
    if M.lastError==message then return false end
    M.lastError = message
    log.w(message)
    alert_gateway(browser.name .. " shortcuts: " .. message, {
        id = "brave-shortcuts", color = "warn", seconds = 4,
    })
    return false
end

local function nativeWindow(app)
    local ax = hs.axuielement.applicationElement(app)
    if not ax then return end
    ax:setTimeout(0.15)
    local win = ax:attributeValue("AXFocusedWindow")
    -- Chromium can return a focus proxy (AXGroup). Its AXWindow points to
    -- the real native window; searching the proxy would find no controls.
    if win and win:attributeValue("AXRole") ~= "AXWindow" then
        win = win:attributeValue("AXWindow")
    end
    if win and win:attributeValue("AXRole") == "AXWindow" then return win end
end

local function searchAlreadyFocused(app)
    local ax = hs.axuielement.applicationElement(app)
    ax:setTimeout(0.15)
    local element = ax:attributeValue("AXFocusedUIElement")
    if not element or element:attributeValue("AXRole") ~= "AXComboBox" then return false end
    local title = element:attributeValue("AXTitle")
    if type(title) ~= "string" or not title:lower():match("^search tabs") then return false end
    -- Tab Search renders browser WebUI inside a native alert-dialog window.
    -- An ARIA dialog in a page is *inside* its AXWebArea, so it cannot supply
    -- the native dialog ancestor outside that area required here.
    local sawWebArea, nativeDialog = false, false
    for _ = 1, 16 do
        local role = element:attributeValue("AXRole")
        if role == "AXWebArea" then sawWebArea = true end
        if sawWebArea and element:attributeValue("AXSubrole") == "AXApplicationAlertDialog" then
            nativeDialog = true
        end
        if role == "AXWindow" then return nativeDialog end
        element = element:attributeValue("AXParent")
        if not element then return false end
    end
    return false
end

local function isTabSearch(element, role)
    if role ~= "AXButton" and role ~= "AXPopUpButton" and role ~= "AXMenuButton" then return false end
    if element:attributeValue("AXEnabled") == false then return false end
    for _, attribute in ipairs({"AXTitle", "AXDescription"}) do
        local label = element:attributeValue(attribute)
        if type(label) == "string" then
            label = label:lower():gsub("%.%.%.$", ""):gsub("…$", "")
            if label == "tab search" or label == "search tabs" or label == "list all tabs" or label == "show tab overview" then return true end
        end
    end
    return false
end

local function findTabSearch(win)
    local cached = M.searchButton
    if M.searchWindow == win and cached and cached:isValid() and
        isTabSearch(cached, cached:attributeValue("AXRole")) then return cached end
    M.searchButton, M.searchWindow = nil, nil

    -- Stay in browser chrome. In particular, never descend into AXWebArea:
    -- a page button named "Tab search" must not become a browser action.
    local skipChildren = {
        AXWebArea = true, AXRadioButton = true, AXTab = true,
        AXRow = true, AXTextField = true, AXStaticText = true,
        AXMenu = true, AXMenuBar = true,
    }
    local queue, index = {{element = win, depth = 0}}, 1
    local started = hs.timer.absoluteTime()
    while index <= #queue and index <= 250 and hs.timer.absoluteTime() - started < 5e8 do
        local entry = queue[index]
        index = index + 1
        local element = entry.element
        local role = element:attributeValue("AXRole")
        if isTabSearch(element, role) then
            M.searchWindow, M.searchButton = win, element
            return element
        end
        if entry.depth < 14 and not skipChildren[role] then
            for _, child in ipairs(element:attributeValue("AXChildren") or {}) do
                queue[#queue + 1] = {element = child, depth = entry.depth + 1}
                if #queue >= 250 then break end
            end
        end
    end
end

local nativeCycle=browser.nativeMRU and dofile(nightdir .. "/hammerspoon/browser/brave-native-cycle.lua")(braveInFront)
function M.finishRecency()
    if nativeCycle then nativeCycle.finish() else M.tabRecency.finish() end
end

function M.recency(direction)
    if nativeCycle then return nativeCycle.press(direction) end
    return M.tabRecency.cycle(direction)
end

function M.newTab()
    local app = braveInFront()
    if not app then return false end
    hs.axuielement.applicationElement(app):setTimeout(0.15)
    -- Select the native menu action, rather than sending Cmd+T to the page.
    if app:selectMenuItem({"File", "New Tab"}) then
        M.lastError = nil
        return true
    end
    return unavailable("New Tab menu action unavailable")
end

function M.history(direction)
    local app = braveInFront()
    if not app then return false end
    M.finishRecency()
    local title=direction==-1 and "Back" or "Forward"
    for _,path in ipairs({{"History",title},{"View","Go " .. title},{"View",title}}) do
        local item=app:findMenuItem(path)
        -- A disabled history boundary is a normal no-op.
        if item then
            if not item.enabled then return false end
            if app:selectMenuItem(path) then M.lastError=nil;return true end
        end
    end
    return unavailable("History menu action unavailable")
end

function M.tabSearch()
    local app = braveInFront()
    if not app then return false end
    if searchAlreadyFocused(app) then M.lastError = nil; return true end
    local paths=browser.kind=="safari" and {{"View","Show Tab Overview"},{"View","Show All Tabs"}} or
        {{"Tab","Search Tabs"},{"Window","Search Tabs"}}
    for _,path in ipairs(paths) do
        if app:findMenuItem(path) and app:selectMenuItem(path) then M.lastError=nil;return true end
    end
    local win = nativeWindow(app)
    local button = win and findTabSearch(win)
    if button and button:performAction("AXPress") then
        M.lastError = nil
        return true
    end
    M.searchButton, M.searchWindow = nil, nil
    return unavailable("Tab Search button unavailable; show the browser tab strip and try again")
end

local function schedule(action)
    local app = braveInFront()
    if not app or M.pending then return end
    local pid = app:pid()
    -- Return from the hotkey handler before any accessibility round trips.
    -- Recheck focus at dispatch, so switching apps never acts on a stale one.
    M.pending = hs.timer.doAfter(0, function()
        M.pending = nil
        local current = braveInFront()
        if not current or current:pid() ~= pid then return end
        local ok, err = pcall(action)
        if not ok then unavailable(tostring(err)) end
    end)
end

-- The helper writes both PIDs after its event tap and Automation access are
-- ready. Validate the running app as a crash can leave an old marker on disk.
local function hasSwiftCycle(app)
    local file=io.open(os.getenv("HOME") .. "/Library/Caches/org.nightmachinery.BraveCycle/ready","r")
    if not file then return false end
    local owner,target=file:read("*n","*n")
    file:close()
    if not owner or target~=app:pid() then return false end
    local helper=hs.application.applicationForPID(owner)
    return helper and helper:bundleID()=="org.nightmachinery.BraveCycle"
end

function M.sync()
    local app = braveInFront()
    local active = app ~= nil
    local external = active and nativeCycle and hasSwiftCycle(app)
    if active~=M.wasActive then
        M.wasActive=active
        if active and M.tabRecency then M.tabRecency.watch() end
        if not active and M.tabRecency then M.tabRecency.finish() end
    end
    if (not active or external) and nativeCycle then nativeCycle.cancel() end
    for _, binding in ipairs(M.hotkeys) do
        if active and not (external and (binding==M.older or binding==M.newer)) then
            if not binding:enable() then unavailable("could not register a browser hotkey") end
        else
            binding:disable()
        end
    end
end

function M.stop()
    M.finishRecency()
    if nativeCycle then nativeCycle.cancel() end
    if M.flags then M.flags:stop() end
    if M.ownerWatcher then M.ownerWatcher:stop() end
    if M.tabRecency then M.tabRecency.stop() end
    if M.transport then M.transport.stop() end
    if M.bitwarden then M.bitwarden.stop() end
    if M.chatgpt then M.chatgpt.stop() end
    if M.claude then M.claude.stop() end
    if M.gemini then M.gemini.stop() end
    for _,variant in pairs(M.omniVariants or {}) do variant.stop() end
    if M.browserHistory then M.browserHistory.stop() end
    if M.tabs then M.tabs.stop() end
    if M.pending then M.pending:stop(); M.pending = nil end
    if M.watcher then M.watcher:stop(); M.watcher = nil end
    for _, binding in ipairs(M.hotkeys) do binding:delete() end
    M.hotkeys = {}
    M.searchButton, M.searchWindow = nil, nil
end

if browser.kind=="firefox" then
    M.transport=dofile(nightdir .. "/hammerspoon/browser/firefox.lua")({bundleID=bundleID,inFront=braveInFront})
end
M.tabs = dofile(nightdir .. "/hammerspoon/brave/tabs.lua")({
    bundleID=bundleID,transport=M.transport and M.transport.request,waitForNavigation=browser.kind=="firefox",timeout=browser.kind=="safari" and 12 or 6,
    braveInFront = braveInFront, unavailable = unavailable,
    clearError = function() M.lastError=nil end,
    submitChatGPT = function(opened, query, done) return M.chatgpt.submit(opened, query, done) end,
    submitClaude = function(opened, query, done) return M.claude.submit(opened, query, done) end,
    submitGemini = function(opened, query, done) return M.gemini.submit(opened, query, done) end,
})
if not browser.nativeMRU then
    M.tabRecency=dofile(nightdir .. "/hammerspoon/browser/recency.lua")({engine=M.tabs,inFront=braveInFront,nativeWindow=nativeWindow})
end
M.chatgpt = dofile(nightdir .. "/hammerspoon/brave/chatgpt-submit.lua")({
    engine=M.tabs, braveInFront=braveInFront, nativeWindow=nativeWindow, unavailable=unavailable,
})

M.claude = dofile(nightdir .. "/hammerspoon/brave/claude-submit.lua")({
    engine=M.tabs, braveInFront=braveInFront, nativeWindow=nativeWindow, unavailable=unavailable,
})

M.gemini = dofile(nightdir .. "/hammerspoon/brave/gemini-submit.lua")({
    engine=M.tabs, braveInFront=braveInFront, nativeWindow=nativeWindow, unavailable=unavailable,
})

M.searchAliases = dofile(nightdir .. "/hammerspoon/brave/search-aliases.lua")({
    unavailable=unavailable,
})
M.bookmarkStore = dofile(nightdir .. "/hammerspoon/brave/bookmarks.lua")({})
M.browserHistory = dofile(nightdir .. "/hammerspoon/brave/history.lua")({browser=browser.id})
M.variantConfig = dofile(nightdir .. "/hammerspoon/brave/omni-variants.lua")
M.omniVariants={}
M.tabCache={}
local variants=M.variantConfig.load(unavailable)
for _,variant in ipairs(variants) do
    M.omniVariants[variant.id]=dofile(nightdir .. "/hammerspoon/brave/omni-prompt.lua")({
        engine=M.tabs, bookmarks=M.bookmarkStore, history=M.browserHistory, tabCache=M.tabCache,
        braveInFront=braveInFront, unavailable=unavailable, searchAliases=M.searchAliases,
        id=variant.id,name=variant.name, sources=variant.sources, magic=variant.magic, queryActions=variant.queryActions,
    })
    if variant.sources.history then M.browserHistory.start() end
end
-- Keep the established console aliases when their default IDs exist.
M.omniPrompt=M.omniVariants.omni
M.bookmarks=M.omniVariants.bookmarks
function M.showOmni(id)
    local selected=M.omniVariants[id]
    if not selected or not braveInFront() then return false end
    for _,variant in pairs(M.omniVariants) do variant.cancel() end
    M.finishRecency()
    return selected.show()
end
M.bitwarden = dofile(nightdir .. "/hammerspoon/brave/bitwarden.lua")({
    braveInFront = braveInFront, nativeWindow = nativeWindow,
    unavailable = unavailable, clearError = function() M.lastError=nil end,
})

M.older = hs.hotkey.new({"cmd"}, "n", function() M.recency(1) end)
M.newer = hs.hotkey.new({"cmd"}, "m", function() M.recency(-1) end)
M.hotkeys = {
    hs.hotkey.new({"cmd"}, "b", function() schedule(function() M.finishRecency(); M.bitwarden.open() end) end),
    hs.hotkey.new({"cmd", "fn"}, "left", function() schedule(function() M.history(-1) end) end),
    hs.hotkey.new({"cmd", "fn"}, "right", function() schedule(function() M.history(1) end) end),
    M.older, M.newer,
    hs.hotkey.new({"cmd", "fn"}, "up", function() schedule(function() M.finishRecency(); M.tabs.step(-1) end) end),
    hs.hotkey.new({"cmd", "fn"}, "down", function() schedule(function() M.finishRecency(); M.tabs.step(1) end) end),
    hs.hotkey.new({"cmd"}, "/", function() schedule(M.newTab) end),
    hs.hotkey.new({"cmd", "shift"}, "/", function() schedule(M.tabSearch) end),
}
for _,variant in ipairs(variants) do
    local id=variant.id
    M.hotkeys[#M.hotkeys+1]=hs.hotkey.new(variant.mods,variant.key,function()
        schedule(function() M.showOmni(id) end)
    end)
end
M.flags = hs.eventtap.new({hs.eventtap.event.types.flagsChanged}, function(event)
    -- Other modifier events (including our posted Ctrl release) can carry
    -- flags without Cmd. Only a left/right Command transition ends a hold.
    local key=event:getKeyCode()
    if (key==54 or key==55) and not event:getFlags().cmd then M.finishRecency() end
    return false
end):start()
if nativeCycle then
    M.ownerWatcher=hs.distributednotifications.new(M.sync,"org.nightmachinery.BraveCycle.ready"):start()
end
M.sync()
return M
end
