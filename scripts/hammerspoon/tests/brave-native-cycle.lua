local factory=dofile("browser/brave-native-cycle.lua")
local pending,posted={},{}
local app={pid=function()return 123 end}
local front,ctrl=app,false
hs={timer={doAfter=function(_,fn)
    local timer={run=fn,stop=function(self)self.run=nil end}
    pending[#pending+1]=timer
    return timer
end},eventtap={checkKeyboardModifiers=function()return {ctrl=ctrl}end,event={
    newKeyEvent=function(mods,key,down)
        local event={setFlags=function(self)return self end}
        function event:post(target)
            assert(target==app)
            if mods=="ctrl" then assert(key==false);posted[#posted+1]="release"
            else
                assert(key=="tab" and mods[1]=="ctrl")
                posted[#posted+1]=(mods[2]=="shift" and "M" or "N")..(down and "+" or "-")
            end
        end
        return event
    end}}}
local function flush()
    while #pending>0 do
        local timer=table.remove(pending,1)
        if timer.run then timer.run() end
    end
end
local cycle=factory(function()return front end)
cycle.press(1)
assert(table.concat(posted," ")=="N+ N-") -- input moves before Cmd release
cycle.press(1);cycle.press(1);flush()
assert(table.concat(posted," ")=="N+ N- N+ N- N+ N-")
cycle.finish();flush();assert(posted[#posted]=="release")
posted={}
cycle.press(1);cycle.press(1);cycle.press(-1);cycle.press(-1)
cycle.finish();cycle.press(1);cycle.finish();flush()
assert(table.concat(posted," ")=="N+ N- M+ M- release N+ N- release")
posted={}
cycle.press(-1);cycle.press(1);front=nil;flush();front=app
assert(table.concat(posted," ")=="M+ M-")
ctrl=true;cycle.press(1);cycle.finish();flush()
assert(posted[#posted]=="N-") -- physical Ctrl owns its release
print("Brave native cycle: immediate NNN, canceled steps, separate holds, focus loss and physical Ctrl passed")
