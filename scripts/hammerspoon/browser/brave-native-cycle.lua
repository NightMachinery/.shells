-- Send Brave one native Ctrl+Tab gesture per physical Command hold. Post only
-- Tab key events during the gesture; a synthesized full chord releases Ctrl
-- after each press and would restart Brave's recency list.
return function(inFront)
    local cycle = {}
    local queue, held, timer = {}, nil, nil

    local function release(gesture,app)
        local flags=hs.eventtap.checkKeyboardModifiers()
        if gesture.started and not flags.ctrl then
            hs.eventtap.event.newKeyEvent("ctrl",false):setFlags(flags):post(app)
        end
    end

    function cycle.cancel()
        if timer then timer:stop(); timer=nil end
        local app=inFront()
        if app and queue[1] and queue[1].pid==app:pid() then release(queue[1],app) end
        queue, held = {}, nil
    end

    local function drain()
        timer=nil
        local gesture=queue[1]
        if not gesture then return end
        local app=inFront()
        if not app or app:pid()~=gesture.pid then cycle.cancel(); return end

        if gesture.steps~=0 then
            local direction=gesture.steps>0 and 1 or -1
            local mods=direction==1 and {"ctrl"} or {"ctrl","shift"}
            gesture.steps=gesture.steps-direction
            hs.eventtap.event.newKeyEvent(mods,"tab",true):post(app)
            hs.eventtap.event.newKeyEvent(mods,"tab",false):post(app)
            gesture.started=true
        elseif gesture~=held then
            release(gesture,app)
            table.remove(queue,1)
        else
            return
        end
        if #queue>0 then timer=hs.timer.doAfter(0,drain) end
    end

    function cycle.press(direction)
        local app=inFront()
        if not app then cycle.cancel(); return end
        if held and held.pid~=app:pid() then cycle.cancel() end
        if not held then
            held={pid=app:pid(),steps=0}
            queue[#queue+1]=held
        end
        held.steps=held.steps+direction
        if not timer then drain() end
        return true
    end

    function cycle.finish()
        if not held then return end
        held=nil
        if not timer then drain() end
    end
    return cycle
end
