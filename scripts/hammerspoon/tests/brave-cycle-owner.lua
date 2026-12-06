-- Run from hammerspoon/. Exercise the real controller without any live hotkeys.
local controller=assert(loadfile("browser/controller.lua"))()
local marker,helper,ownerChanged,front=nil,nil,nil,true
local app={pid=function() return 42 end,bundleID=function() return "com.brave.Browser" end}
local function observer() return {start=function(self) return self end,stop=function() end} end
hs={
    application={
        frontmostApplication=function() return front and app end,
        applicationForPID=function(pid) assert(pid==7);return helper end,
    },
    hotkey={new=function()
        return {enable=function(self) self.enabled=true;return self end,
                disable=function(self) self.enabled=false end,delete=function() end}
    end},
    distributednotifications={new=function(callback) ownerChanged=callback;return observer() end},
    eventtap={new=observer,event={types={flagsChanged=1}}},
    logger={new=function() return {} end},
}
nightdir="."
local actualOpen=io.open
io.open=function(path,mode)
    if not path:find("/org.nightmachinery.BraveCycle/ready",1,true) then return actualOpen(path,mode) end
    if marker then return {read=function() return table.unpack(marker) end,close=function() end} end
end
dofile=function(path)
    if path:find("omni%-variants") then return {load=function() return {} end} end
    return function() return {cancel=function() end,stop=function() end,finish=function() end} end
end
local browser=controller({id="brave",bundleID="com.brave.Browser",nativeMRU=true})
assert(browser.older.enabled and browser.newer.enabled)
marker={7,42}
helper={bundleID=function() return "org.nightmachinery.BraveCycle" end}
ownerChanged()
assert(not browser.older.enabled and not browser.newer.enabled and browser.hotkeys[1].enabled)
helper=nil
browser.sync()
assert(browser.older.enabled and browser.newer.enabled)
marker={7,17}
ownerChanged()
assert(browser.older.enabled and browser.newer.enabled)
front=false
browser.sync()
assert(not browser.older.enabled and not browser.hotkeys[1].enabled)
browser.stop()
print("Swift ownership: default, ready, crashed, stale browser PID, focus scoping passed")
