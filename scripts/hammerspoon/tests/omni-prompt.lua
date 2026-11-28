-- Run from hammerspoon/: lua tests/omni-prompt.lua
nightdir='..'
local pending, opened, selected = {}, {}, {}
local front=true
local pid,now=1234,0
local app={pid=function()return pid end}
local activeChooser
local field={setTimeout=function(self)return self end}
function field:attributeValue(k)
 if k=='AXRole' then return 'AXTextField' end
 if k=='AXValue' then return activeChooser and activeChooser.text end
end
function field:setAttributeValue(k,v)
 assert(k=='AXSelectedTextRange');activeChooser.range=v;return self
end
hs={
 settings={get=function()return nil end,set=function()end},
 screen={mainScreen=function()return {frame=function()return {w=1280}end}end},
 processInfo={processID=123},
 axuielement={applicationElement=function(pid)
  assert(pid==123)
  return {setTimeout=function(self)return self end,attributeValue=function(_,key)
   assert(key=='AXFocusedUIElement');return activeChooser and field
  end}
 end},
 timer={absoluteTime=function()return now end,doAfter=function(_,fn)
  local t={fn=fn,stop=function(self)self.stopped=true end}
  pending[#pending+1]=t;return t
 end},
 eventtap={event={types={keyDown=10}},new=function()
  return {start=function()end,stop=function()end}
 end},
 chooser={new=function(completion)
  local c={text='',visible=false,items={},completion=completion}
  function c:query(v)if v==nil then return self.text end;self.text=v;return self end
  function c:choices(v)self.items=v;return self end
  function c:queryChangedCallback(fn)self.changed=fn;return self end
  function c:showCallback(fn)self.onShow=fn;return self end
  function c:hideCallback(fn)self.onHide=fn;return self end
  function c:placeholderText(v)self.placeholder=v;return self end
  function c:width()return self end
  function c:rows()return self end
  function c:enableDefaultForQuery()return self end
  function c:selectedRowContents()return self.items[1] end
  function c:isVisible()return self.visible end
  function c:show()self.visible=true;activeChooser=self;self.range={location=0,length=#self.text};if self.onShow then self.onShow() end;return self end
  function c:hide()self.visible=false;if self.onHide then self.onHide() end;return self end
  function c:cancel()self:hide();self.completion(nil) end
  function c:delete()self.deleted=true end
  return c
 end},
}
dofile('core/chooser-search.lua')
ChooserSearch.inputColor=function(c,color)c.inputColor=color;return c end
local function flush()
 local work=pending;pending={}
 for _,t in ipairs(work)do if not t.stopped then t.fn() end end
end
local function typeQuery(c,q)c:query(q);c.changed(q) end
local function make()
 return dofile('brave/omni-prompt.lua')({
  braveInFront=function()return front and app end,
  bookmarks={read=function()return {{text='Bookmark',url='https://example.org/bookmark'}} end},
  searchAliases={apply=function(rows)return rows end},unavailable=error,
  engine={
   listTabs=function(fn)fn({ok=true,activeTabId='42',tabs={{title='Help tab',index=3,windowNumber=1,tabId='42',url='https://example.org/'}}})end,
   selectTab=function(id)selected[#selected+1]=id end,
   openBookmark=function(url)opened[#opened+1]=url end,
   openURL=function(url)opened[#opened+1]=url end,
  },
 })
end
local o=make();assert(o.show());assert(o.queryActions.targetTabId=='42')
assert(o.chooser.items[1].subText=='Tab 3 · Window 1 · https://example.org/')
o.queryActions.toggleMode();assert(o.queryActions.replace)
assert(o.show('fresh'));assert(not o.queryActions.replace and o.queryActions.targetTabId=='42')
o.queryActions.toggleMode();assert(o.show('.s ',true));assert(o.queryActions.replace)
o.queryActions.toggleMode()

typeQuery(o.chooser,'.help')
assert(o.queryActions.key(36,{}));assert(not o.chooser.visible and not o.helpChooser.visible)
flush();assert(o.helpChooser.visible and #o.helpChooser.items==13 and #opened==0)
-- Every displayed magic resolves through the same registry as routing.
for _,row in ipairs(o.helpChooser.items)do assert(o.queryActions.magic(row.prefix..' query')) end
typeQuery(o.helpChooser,'scholar semantic')
assert(#o.helpChooser.items==1 and o.helpChooser.items[1].prefix=='.s')
local choice=o.helpChooser.items[1];o.helpChooser:hide();o.helpChooser.completion(choice)
assert(not o.chooser.visible);flush()
assert(o.chooser.visible and o.chooser:query()=='.s ' and #opened==0 and #selected==0)
assert(o.chooser.range.location==3 and o.chooser.range.length==0)
-- Typing after choosing a magic appends to its prefix instead of replacing it.
local range=o.chooser.range
local value=o.chooser:query()
typeQuery(o.chooser,value:sub(1,range.location)..'papers'..value:sub(range.location+range.length+1))
assert(o.chooser:query()=='.s papers')
-- Exact .help is the only command; modified Enter still uses the whole input.
assert(not o.queryActions.help(' .help') and not o.queryActions.help('.help '))
typeQuery(o.chooser,'.help');assert(o.queryActions.key(36,{shift=true}));flush()
assert(opened[1]=='https://www.google.com/search?q=.help')
-- Escape from help performs no navigation or prefill.
assert(o.show());typeQuery(o.chooser,'.help');assert(o.queryActions.key(36,{}));flush()
o.helpChooser:cancel();flush();assert(not o.chooser.visible and #opened==1)
-- Deferred help cannot steal focus after switching apps, or survive a reload.
assert(o.show());typeQuery(o.chooser,'.help');o.queryActions.key(36,{})
front=false;flush();assert(not o.helpChooser.visible);front=true
assert(o.show());typeQuery(o.chooser,'.help');o.queryActions.key(36,{})
o.stop();flush();assert(not o.helpChooser.visible and o.helpChooser.deleted)
local other=make();other.showHelp();local row=other.helpChooser.items[1]
other.helpChooser:hide();other.helpChooser.completion(row);other.stop();flush()
assert(not other.chooser.visible and other.pendingHelp==nil)
print('Omni magic cheatsheet tests passed')

-- Disabled sources do no I/O. History results arrive after local rows.
local tabCallback,historyCallback,tabReads,historyReads,bookmarkReads
local warnings={}
tabReads,historyReads,bookmarkReads=0,0,0
local function variant(sources,features,tabCache)
 return dofile('brave/omni-prompt.lua')({
  sources=sources,tabCache=tabCache,name='Test',magic=not features or features.magic,queryActions=not features or features.actions,
  braveInFront=function()return front and app end,
  bookmarks={read=function()bookmarkReads=bookmarkReads+1;return {{text='Saved',url='https://example.org/saved'}} end},
  history={search=function(query,options,fn)
   historyReads=historyReads+1;historyCallback=fn
   assert(type(options.aliases)=='table' and type(options.exclude)=='table')
  end},
  searchAliases={apply=function(rows)return rows end},unavailable=function(err)warnings[#warnings+1]=err end,
  engine={listTabs=function(fn)tabReads=tabReads+1;tabCallback=fn end,
   openBookmark=function(url)opened[#opened+1]=url end,selectTab=function(id)selected[#selected+1]=id end,
   openURL=function(url)opened[#opened+1]=url end},
 })
end
local v=variant({tabs=true,bookmarks=true,history=true})
assert(v.show());assert(v.chooser.visible and v.chooser.items[1].kind=='bookmark' and historyReads==0)
tabCallback({ok=true,tabs={{title='Current',url='https://example.org/',index=1,windowNumber=1,tabId='9'}}})
assert(v.chooser.visible and #v.chooser.items==2 and v.historyPending)
historyCallback({ok=true,total=5000,history={{title='Historical paper',url='https://archive.example.org/paper'}}})
assert(#v.chooser.items==3 and not v.historyPending and v.historyTotal==5000)
assert(v.chooser.items[3].kind=='history' and v.chooser.items[3].subText=='History · https://archive.example.org/paper')
typeQuery(v.chooser,'historical archive.example');assert(#v.chooser.items==1)
v.chooser.completion(v.chooser.items[1]);assert(opened[#opened]=='https://archive.example.org/paper')
flush() -- stale remote completion remains harmless
local reads=historyReads
local b=variant({bookmarks=true},{magic=false,actions=false});b.show()
assert(#b.chooser.items==1 and tabReads==1 and historyReads==reads and bookmarkReads==2)
assert(not b.queryActions.key(36,{cmd=true}) and not b.queryActions.magic('.c test'))
-- Plain no-match Enter waits for the latest history response instead of Googling early.
local h=variant({history=true});h.show();local old=historyCallback
local count=#opened
typeQuery(h.chooser,'deep paper');assert(h.queryActions.key(36,{}));assert(#opened==count)
flush();old({ok=true,history={}});assert(h.historyPending and #opened==count)
historyCallback({ok=true,total=5000,history={{title='Deep paper',url='https://example.org/deep'}}})
flush();assert(opened[#opened]=='https://example.org/deep' and not h.chooser.visible)
local no=variant({history=true});no.show()
typeQuery(no.chooser,'no match');assert(no.queryActions.key(36,{}));flush()
historyCallback({ok=true,total=5000,history={}});flush()
assert(opened[#opened]=='https://www.google.com/search?q=no%20match')
local stale=variant({history=true});stale.show();old=historyCallback
stale.cancel();old({ok=true,history={{title='Old',url='https://example.org/old'}}});assert(not stale.chooser.visible)
stale.show();old=historyCallback;typeQuery(stale.chooser,'new');flush()
old({ok=true,history={{title='Wrong new',url='https://example.org/wrong'}}});assert(#stale.chooser.items==0)
historyCallback({ok=false,error='History unavailable'});assert(stale.chooser.visible and #warnings==1)
-- The browser can answer after typing, accepting, cancelling or reopening.
local sessionCache={}
local slow=variant({tabs=true},nil,sessionCache)
local live={ok=true,activeTabId='fresh',tabs={{title='Late tab',url='https://example.org/late',index=1,windowNumber=1,tabId='fresh'}}}
slow.show();typeQuery(slow.chooser,'Late');assert(slow.queryActions.key(36,{}))
tabCallback(live);flush()
assert(selected[#selected]=='fresh' and slow.chooser:query()=='Late')
slow.show();assert(slow.chooser.items[1].tabId=='fresh' and slow.queryActions.targetTabId==nil)
slow.queryActions.toggleMode()
local options
slow.queryActions.captureAction(function(opts) options=opts end)()
assert(not options);tabCallback({ok=true,activeTabId='different',tabs={}})
assert(options.replace and options.tabId=='different')
slow.show();assert(#slow.chooser.items==0) -- successful empty list replaces previous rows
slow.cancel();tabCallback(live) -- closed before discovery finished
now=24*60*60*1e9;slow.show();assert(slow.chooser.items[1].tabId=='fresh')
tabCallback({ok=false,error='Read timed out'})
assert(warnings[#warnings]=='Read timed out' and slow.chooser.items[1].tabId=='fresh')
slow.cancel()
local sibling=variant({tabs=true},nil,sessionCache)
sibling.show();assert(sibling.chooser.items[1].tabId=='fresh')
local oldSessionReply=tabCallback
sibling.cancel()
pid=pid+1;slow.show();assert(#slow.chooser.items==0)
oldSessionReply(live);assert(not sessionCache.tabs)
local obsolete=tabCallback
slow.cancel();slow.show();obsolete(live);assert(#slow.chooser.items==0)
slow.stop();sibling.stop()
v.stop();b.stop();h.stop();no.stop();stale.stop()
print('Omni asynchronous variants, stale responses and pending Enter tests passed')

-- Bookmark usage is shared across variants, survives reload, and never mutates
-- cached parser rows. Failed opens, history selections and cancellation do not rank.
local prefs,writes={},0
hs.settings={get=function(k)return prefs[k]end,set=function(k,v)prefs[k]=v;writes=writes+1 end}
dofile('core/chooser-search.lua')
ChooserSearch.inputColor=function(c,color)c.inputColor=color;return c end
local cached={{text='First',url='https://example.org/first'},{text='Second',url='https://example.org/second'},
 {text='Third',url='https://example.org/third'}}
local succeeded=true
local function ranked(tabs)
 return dofile('brave/omni-prompt.lua')({sources={tabs=tabs,bookmarks=true},magic=false,queryActions=false,
  braveInFront=function()return true end,unavailable=error,
  bookmarks={read=function()return cached end},searchAliases={apply=function(rows)return rows end},
  engine={listTabs=function(cb)cb({ok=true,activeTabId='1',tabs={{title='Tab',url='https://example.org/tab',index=1,windowNumber=1,tabId='1'}}})end,
   openBookmark=function(_,_,cb)cb({ok=succeeded})end,selectTab=function()end},
 })
end
local only=ranked(false);only.show();assert(only.chooser.items[1].text=='First')
only.chooser.completion(only.chooser.items[3]);assert(writes==1)
local mixed=ranked(true);mixed.show()
assert(mixed.chooser.items[1].kind=='tab' and mixed.chooser.items[2].text=='Third')
assert(mixed.chooser.items[3].text=='First' and mixed.chooser.items[4].text=='Second')
assert(cached[1].text=='First' and cached[3].text=='Third' and cached[1].order==nil)
succeeded=false;mixed.chooser.completion(mixed.chooser.items[4]);assert(writes==1)
only.chooser.completion(nil);assert(writes==1)
only.stop();mixed.stop()
dofile('core/chooser-search.lua')
ChooserSearch.inputColor=function(c,color)c.inputColor=color;return c end
only=ranked(false);only.show();assert(only.chooser.items[1].text=='Third')
assert(only.chooser.items[2].text=='First' and only.chooser.items[3].text=='Second')
only.stop()
print('Bookmark recency shares variants, preserves grouping/cache/file fallback, persists, and ignores failed opens')
