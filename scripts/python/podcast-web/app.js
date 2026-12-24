'use strict';
const $ = id => document.getElementById(id);
$('theme').value = document.documentElement.dataset.theme || 'light';
$('theme').onchange = () => {
  const theme = $('theme').value;
  document.documentElement.dataset.theme = theme;
  try { localStorage.setItem('podcast-web-theme', theme); } catch {}
};
const state = {data:null, page:0, size:40, selected:new Set(), visible:[], pending:0, loading:false, podcast:null, channelToken:0, feedSources:new Set(), downloadBaseline:null, rebaseDownloads:false};
const preferences = ['hide-downloaded','hide-archived','hide-shorts','min-length','max-length','playlist','sort','search'];
const normalize = s => String(s||'').normalize('NFKC').replace(/ي/g,'ی').replace(/ك/g,'ک').toLocaleLowerCase().replace(/[\u200c\u200d]/g,'');
const node = (tag, text, cls) => {const e=document.createElement(tag); if(text!==undefined)e.textContent=text;if(cls)e.className=cls;return e;};
function link(text,url){const a=node('a',text);a.href=url;a.target='_blank';a.rel='noopener';return a;}
function button(text,fn,cls){const b=node('button',text,cls);b.onclick=fn;return b;}
function notice(message,error=false){$('notice').textContent=message;$('notice').className=error?'error':'';}
async function request(path,data){
  const podcast=state.podcast;
  let target='api/'+path;
  if(!data&&path==='catalog'&&podcast)target+='?podcast='+encodeURIComponent(podcast);
  const response=await fetch(target,{cache:'no-store',...(data?{method:'POST',headers:{'Content-Type':'application/json','X-Podcast-Action':'1'},body:JSON.stringify({...data,...(data.podcast?{}:podcast?{podcast}:{})})}:{})});
  if(!response.ok){let message=`Request failed (${response.status}). Your login may have expired; reload the page.`;try{message=(await response.json()).error||message;}catch{}throw Error(message);}
  if(!response.headers.get('content-type')?.includes('application/json'))throw Error('Your login may have expired. Reload the page to sign in.');
  return response.json();
}
async function action(path,data){if(path==='download')$('download-queue').open=true;state.pending++;try{await request(path,data);await load();}catch(e){notice(e.message,true);}finally{state.pending--;}}
function save(){try{const p={};preferences.forEach(id=>p[id]=$(id).type==='checkbox'?$(id).checked:$(id).value);localStorage.setItem('podcast-web-preferences',JSON.stringify(p));}catch{}}
function selectedCount(){const count=state.selected.size;$('selection').textContent=count?`${count} selected`:'';['bulk-download','bulk-archive','bulk-restore'].forEach(id=>$(id).disabled=!count);$('select-page').checked=state.visible.length>0&&state.visible.every(e=>state.selected.has(e.id));$('select-page').indeterminate=!$('select-page').checked&&state.visible.some(e=>state.selected.has(e.id));}
function duration(n){if(!n)return '';const m=Math.floor(n/60);return m>=60?`${Math.floor(m/60)}h ${m%60}m`:`${m} min`;}
function displayTitle(e) {
  return e.display_title || e.title;
}
const dateLookups = new Map();
const jalaliYearFormat = new Intl.DateTimeFormat('en-u-ca-persian', {year:'numeric', timeZone:'UTC'});
function estimatedEpisodeYears(episode) {
  const cached = /^Around (\d+) Jalali \/ (\d+) Gregorian$/.exec(episode.published_estimate_display || '');
  if (cached) return {jalali:cached[1], gregorian:cached[2]};
  const raw = episode.published_estimate;
  if (!raw || !/^\d{8}$/.test(raw)) return null;
  const year = raw.slice(0,4);
  const day = new Date(`${year}-${raw.slice(4,6)}-${raw.slice(6,8)}T00:00:00Z`);
  if (!Number.isFinite(day.getTime())) return null;
  const jalali = jalaliYearFormat.formatToParts(day).find(part => part.type === 'year')?.value;
  return {jalali:jalaliYearFormat.resolvedOptions().calendar === 'persian' ? jalali : null, gregorian:year};
}
function calendarTile(day, month, year, kind, isoDate) {
  const tile = node('time', undefined, 'calendar-tile ' + kind);
  tile.dateTime = isoDate;
  const detail = node('span', undefined, 'calendar-detail');
  detail.append(node('span', month, 'calendar-month'), node('span', year, 'calendar-year'));
  tile.append(node('span', day, 'calendar-day'), detail);
  return tile;
}
function episodeTiming(weekday, length) {
  const timing = node('span', undefined, 'episode-timing');
  if (weekday) timing.append(node('span', weekday, 'episode-weekday'));
  if (length) timing.append(node('span', length, 'episode-length'));
  return timing;
}
function renderEpisodeDate(episode, catalog) {
  const line = node('div', undefined, 'episode-date');
  const length = duration(episode.duration);
  if (episode.published_display) {
    const date = node('div', undefined, 'dual-date');
    const parts = /^(\d+)\/([A-Za-z]+)\d+\/(\d+) ([A-Za-z]+) (\d+)\/([A-Za-z]+)\d+\/(\d+)$/.exec(episode.published_display);
    const raw = episode.published.replace(/-/g, '');
    const isoDate = `${raw.slice(0,4)}-${raw.slice(4,6)}-${raw.slice(6,8)}`;
    if (parts) {
      const [, jalaliYear, jalaliMonth, jalaliDay, weekday, gregorianDay, gregorianMonth, gregorianYear] = parts;
      date.append(calendarTile(jalaliDay, jalaliMonth, jalaliYear, 'jalali-date', isoDate),
        episodeTiming(weekday, length),
        calendarTile(gregorianDay, gregorianMonth, gregorianYear, 'gregorian-date', isoDate));
    } else {
      const time = node('time', episode.published_display);
      time.dateTime = isoDate;
      line.append(time);
      if (length) line.append(episodeTiming('', length));
      return line;
    }
    const label = episode.source_label === 'Telegram' ? 'Original post date' : 'Original upload date';
    date.title = `${label}: ${episode.published_display}`;
    line.append(date);
  } else {
    const estimate = estimatedEpisodeYears(episode);
    const canCheck = catalog.episode_date_lookup && !episode.local;
    if (estimate) {
      const years = node('div', undefined, 'dual-date estimated-years');
      if (estimate.jalali) {
        const jalali = node('span', `≈ ${estimate.jalali}`, 'calendar-tile jalali-date');
        jalali.title = `Approximate Jalali year ${estimate.jalali}`;
        years.append(jalali);
      }
      if (length) years.append(episodeTiming('', length));
      const gregorian = node('span', `≈ ${estimate.gregorian}`, 'calendar-tile gregorian-date');
      gregorian.title = `Approximate Gregorian year ${estimate.gregorian}`;
      years.append(gregorian);
      line.append(years);
    } else if (length) {
      line.append(episodeTiming('', length));
    }
    if (!canCheck) return line;
    const key = `${catalog.current_podcast}:${episode.id}`;
    const lookup = dateLookups.get(key);
    const check = button(lookup?.pending ? 'Checking date…' :
      estimate ? 'Check exact date' : 'Find upload date', async () => {
      dateLookups.set(key, {pending:true});
      state.pending++;
      render();
      try {
        const date = await request('episode-date', {id:episode.id});
        if (state.data?.current_podcast === catalog.current_podcast) {
          const current = state.data.episodes.find(e => e.id === episode.id);
          if (current) Object.assign(current, date);
        }
        dateLookups.delete(key);
      } catch (error) {
        dateLookups.set(key, {error:error.message});
      } finally {
        state.pending--;
        render();
      }
    }, 'date-lookup');
    check.disabled = !!lookup?.pending;
    check.setAttribute('aria-label', `${check.textContent} for ${displayTitle(episode)}`);
    line.append(check);
    if (lookup?.error) {
      const error = node('span', lookup.error, 'date-error');
      error.setAttribute('role', 'status');
      line.append(error);
    }
  }
  return line;
}
function render() {
  if(!state.data)return;
  renderPlaylistCache();
  const d=state.data,source=$('playlist').value,query=normalize($('search').value).trim();
  if(state.downloadBaseline===null)state.downloadBaseline=new Set(d.episodes.filter(e=>e.audio_url).map(e=>e.id));
  const order=d.memberships[source]||[],positions=new Map(order.map((id,i)=>[id,i]));
  const sourceEpisodes=d.episodes.filter(e=>source==='downloaded'?!!e.audio_url:positions.has(e.id));
const hideDownloaded = $('hide-downloaded').checked, hideArchived = $('hide-archived').checked;
const minutes = id => $(id).value === '' ? null : Number($(id).value);
const minimum = minutes('min-length'), maximum = minutes('max-length');
const invalidLength = [minimum, maximum].some(n => n !== null && (!Number.isFinite(n) || n < 0)) || (minimum !== null && maximum !== null && minimum > maximum);
$('length-error').textContent = invalidLength ? 'Enter nonnegative lengths, with minimum no greater than maximum.' : '';
const lengthActive = minimum !== null || maximum !== null;
const matchesLength = e => !invalidLength && (!lengthActive || (Number.isFinite(e.duration) && e.duration > 0 && (minimum === null || e.duration >= minimum * 60) && (maximum === null || e.duration <= maximum * 60)));
const matchesSearch = e => !query || normalize(displayTitle(e)).includes(query) || normalize(e.title).includes(query) || e.id.includes(query);
const afterDownloaded = sourceEpisodes.filter(e => !hideDownloaded || !e.audio_url || !state.downloadBaseline.has(e.id));
const afterArchived = afterDownloaded.filter(e => !hideArchived || !e.archived);
const afterShorts = afterArchived.filter(e => !$('hide-shorts').checked || !e.is_short);
const afterLength = afterShorts.filter(matchesLength);
let episodes = afterLength.filter(matchesSearch);
const hiddenDownloaded = sourceEpisodes.length - afterDownloaded.length;
const hiddenArchived = afterDownloaded.length - afterArchived.length;
const hiddenShorts = afterArchived.length - afterShorts.length;
const hiddenLength = afterShorts.length - afterLength.length;
const hiddenSearch = afterLength.length - episodes.length;
$('hide-shorts-label').textContent = `Hide YouTube Shorts (${sourceEpisodes.filter(e => e.is_short).length.toLocaleString()})`;
$('hide-downloaded-label').textContent = `Hide downloaded (${sourceEpisodes.filter(e => e.audio_url).length.toLocaleString()})`;
$('hide-archived-label').textContent = `Hide archived (${sourceEpisodes.filter(e => e.archived).length.toLocaleString()})`;
const hiddenReasons = [[hiddenDownloaded, 'downloaded'], [hiddenArchived, 'archived'], [hiddenShorts, 'YouTube Shorts'], [hiddenLength, 'outside your length limits or with unknown length'], [hiddenSearch, 'not matching your search']].filter(([n]) => n).map(([n, reason]) => `${n.toLocaleString()} ${reason}`);
$('filter-summary').hidden = !hiddenReasons.length;
$('filter-description').textContent = `Showing ${episodes.length.toLocaleString()} of ${sourceEpisodes.length.toLocaleString()} episodes. Hidden: ${hiddenReasons.join(', ')}.`;
$('show-all').textContent = `Show all ${sourceEpisodes.length.toLocaleString()}`;

  const sort=$('sort').value;
  const sortByViews=sort==='popular';
  $('popularity-status').hidden=!sortByViews||!episodes.length||episodes.some(e=>Number.isFinite(e.view_count));
  if(sort==='title')episodes.sort((a,b)=>displayTitle(a).localeCompare(displayTitle(b),'fa'));
  else if(sort==='playlist')episodes.sort((a,b)=>(positions.get(a.id)||0)-(positions.get(b.id)||0));
  else {
    const uploads=new Map((d.memberships.uploads||[]).map((id,i)=>[id,i]));
    const newestFirst=(a,b)=>{
      const ai=uploads.get(a.id),bi=uploads.get(b.id);
      if(ai!==undefined&&bi!==undefined)return ai-bi;
      return String(b.published||'').localeCompare(String(a.published||''));
    };
    episodes.sort((a,b)=>{
      if(sortByViews) return (b.view_count ?? -1) - (a.view_count ?? -1) || newestFirst(a,b);
      return sort==='old'?newestFirst(b,a):newestFirst(a,b);
    });
  }
  const pages=Math.max(1,Math.ceil(episodes.length/state.size));
  state.page=Math.min(state.page,pages-1);
  state.visible=episodes.slice(state.page*state.size,(state.page+1)*state.size);
  $('count').textContent=`(${episodes.length.toLocaleString()} of ${sourceEpisodes.length.toLocaleString()})`;
  for(const suffix of ['','-top']){
    $('page'+suffix).textContent=`Page ${state.page+1} of ${pages}`;
    $('previous'+suffix).disabled=state.page===0;
    $('next'+suffix).disabled=state.page>=pages-1;
  }
  const retained=episodes.filter(e=>e.audio_url&&!state.downloadBaseline.has(e.id)).length;
  $('download-retention').textContent=retained?`${retained} completed download${retained===1?'':'s'} kept until refresh.`:'New downloads stay listed until refresh.';
  const container=$('episodes');container.replaceChildren();
  if(!episodes.length)container.append(node('p',query?'No matching episodes. Try another search or turn off a hide filter.':source==='downloaded'&&hideDownloaded?'Turn off “Hide downloaded” to see your downloaded library.':d.refreshes[source]?.status==='loading'?'Loading this catalog from the source…':'No episodes to show. Try turning off the hide filters.','empty'));
  for(const e of state.visible){
    const row=node('article',undefined,'episode');row.dataset.episode=e.id;
    const check=node('input');check.type='checkbox';check.checked=state.selected.has(e.id);
    check.setAttribute('aria-label',`Select ${displayTitle(e)}`);
    check.onchange=()=>{check.checked?state.selected.add(e.id):state.selected.delete(e.id);selectedCount();};
    const body=node('div',undefined,'episode-content');
    const title=node('h3',displayTitle(e));title.dir='auto';body.append(title);
    const date = renderEpisodeDate(e, d);
    if (date.childNodes.length) body.append(date);
    const meta=node('div',undefined,'meta');meta.dir='ltr';
    if(sortByViews && Number.isFinite(e.view_count))meta.append(node('span',`${e.view_count.toLocaleString()} ${e.view_count===1?'view':'views'}`,'episode-views'));
    if(e.is_short)meta.append(node('span','YouTube Short','badge'));
    if(e.archived)meta.append(node('span','Archived','badge archived'));
    const downloadState=node('span',undefined,'download-state');
    if(e.audio_url)downloadState.append(node('span','Downloaded','badge'));
    else if(e.job&&['queued','downloading'].includes(e.job.status))downloadState.append(node('span',e.job.status==='queued'?'Queued':'Downloading…','badge'));
    meta.append(downloadState);
    body.append(meta);
    if(e.job?.status==='error')body.append(node('div',e.job.error,'job-error'));
    const controls=node('div',undefined,'actions');
    if(e.audio_url){
      controls.append(button('Listen',()=>{
        const audio=$('audio-player');$('player').hidden=false;$('playing-title').textContent=displayTitle(e);
        if(audio.getAttribute('src')!==e.audio_url)audio.src=e.audio_url;
        audio.play().catch(()=>{});
      },'primary'),link('Audio ↗',e.audio_url));
    }else{
      const download=button(e.job?.status==='downloading'?'Downloading…':e.job?.status==='queued'?'Queued':e.job?.status==='error'?'Retry':'Download',()=>action('download',{id:e.id}),'primary');
      download.disabled=['queued','downloading'].includes(e.job?.status);controls.append(download);
    }
    if(!e.local)controls.append(link((e.source_label||'YouTube')+' ↗',e.source_url||`https://www.youtube.com/watch?v=${e.id}`));
    if(e.job?.status==='error')controls.append(button('View log',()=>showDownloadLog(e)));
    controls.append(button(e.archived?'Restore':'Archive',()=>action('archive',{ids:[e.id],archived:!e.archived})));
    row.append(check,body,controls);container.append(row);
  }
  const plink=$('playlist-link');plink.hidden=['uploads','downloaded'].includes(source);
  plink.href=`https://www.youtube.com/playlist?list=${encodeURIComponent(source)}`;
  selectedCount();
}
function renderPlaylists(){const select=$('playlist'),previous=select.value;select.replaceChildren();for(const [value,text] of [['uploads','All episodes'],['downloaded','Downloaded library'],...state.data.playlists.map(p=>[p.id,p.title])]){const option=node('option',text);option.value=value;select.append(option);}select.value=[...select.options].some(o=>o.value===previous)?previous:'uploads';$('playlist-count').textContent=`(${state.data.playlists.length})`;const cards=$('playlists');cards.replaceChildren();if(!state.data.playlists.length)cards.append(node('p','No public playlists found. Add a playlist using its YouTube link.','playlist-help'));for(const p of state.data.playlists){const card=node('article',undefined,'playlist-card'),heading=node('h3',p.title);heading.dir='auto';card.dataset.playlist=p.id;card.append(heading,node('p',undefined,'playlist-cache-label playlist-help'),button('Browse episodes',()=>{select.value=p.id;changed({target:select});$('search').scrollIntoView({block:'start',behavior:'smooth'});}),link('YouTube ↗',`https://www.youtube.com/playlist?list=${p.id}`));cards.append(card);}}
async function load(){if(state.loading)return;state.loading=true;const token=state.channelToken;try{const data=await request('catalog');if(token!==state.channelToken)return;const changedPlaylists=state.data?.current_podcast!==data.current_podcast||JSON.stringify(state.data?.playlists)!==JSON.stringify(data.playlists);if(state.downloadBaseline===null||state.rebaseDownloads){state.downloadBaseline=new Set(data.episodes.filter(e=>e.audio_url).map(e=>e.id));state.rebaseDownloads=false;}state.data=data;renderLibrary();renderQueue();$('title').textContent=data.title;document.title=data.title+' · Podcast library';$('feed').href=data.feed_url;if(changedPlaylists)renderPlaylists();render();const loading=Object.entries(data.refreshes).filter(([,v])=>v.status==='loading');const errors=Object.entries(data.refreshes).filter(([,v])=>v.status==='error');const jobs=data.episodes.filter(e=>['queued','downloading'].includes(e.job?.status));const loaded=(data.memberships.uploads||[]).length,downloaded=data.episodes.filter(e=>e.audio_url).length;notice([`${loaded.toLocaleString()} episodes · ${downloaded.toLocaleString()} downloaded`,loading.length?'Updating catalog…':'',jobs.length?`${jobs.length} download${jobs.length===1?'':'s'} in the queue`:'',...errors.map(([s,v])=>`${s==='uploads'?'Episode catalog':s==='playlists'?'Playlists':'Playlist'}: ${v.error}`)].filter(Boolean).join('\n'),!!errors.length);}catch(e){notice(e.message,true);}finally{state.loading=false;}}
async function ensureSource(){if(!state.data)return;const source=$('playlist').value;if(!['uploads','downloaded'].includes(source)&&!state.data?.sources[source]&&state.data?.refreshes[source]?.status!=='loading')await action('refresh',{source});}
function changed(event){if(event?.target?.id==='playlist'&&$('playlist').value==='downloaded')$('hide-downloaded').checked=false;state.page=0;save();render();ensureSource();}
for(const id of preferences)$(id).addEventListener(['search','min-length','max-length'].includes(id)?'input':'change',changed);
$('refresh-list').onclick=async()=>{state.rebaseDownloads=true;await load();};
$('refresh').onclick=async()=>{state.rebaseDownloads=true;await action('refresh',{source:$('playlist').value==='downloaded'?'uploads':$('playlist').value});if((state.data?.source_type || 'youtube')==='youtube'){await action('refresh',{source:'playlists'});await action('refresh',{source:'shorts'});}};
function movePage(delta){state.page+=delta;render();$('episode-list').scrollIntoView({block:'start'});}
for(const suffix of ['','-top']){$('previous'+suffix).onclick=()=>movePage(-1);$('next'+suffix).onclick=()=>movePage(1);}
$('select-page').onchange=()=>{for(const e of state.visible)$('select-page').checked?state.selected.add(e.id):state.selected.delete(e.id);render();};
async function archiveSelection(archived){const podcast=state.podcast,ids=[...state.selected];for(let i=0;i<ids.length;i+=500)await action('archive',{ids:ids.slice(i,i+500),archived,podcast});state.selected.clear();render();}
$('bulk-archive').onclick=()=>archiveSelection(true);$('bulk-restore').onclick=()=>archiveSelection(false);$('bulk-download').onclick=async()=>{const podcast=state.podcast,ids=[...state.selected];state.selected.clear();for(const id of ids)await action('download',{id,podcast});render();};
try{state.podcast=localStorage.getItem('podcast-web-source')||null;const p=JSON.parse(localStorage.getItem('podcast-web-preferences')||'{}');for(const id of preferences){if(p[id]!==undefined){if($(id).type==='checkbox')$(id).checked=p[id];else if(id!=='playlist')$(id).value=p[id];}}state.savedPlaylist=p.playlist;}catch{}
(async()=>{await load();if(state.savedPlaylist&&[...$('playlist').options].some(o=>o.value===state.savedPlaylist)){$('playlist').value=state.savedPlaylist;render();await ensureSource();}})();
setInterval(()=>{if(!document.hidden&&!state.pending){const active=state.data&&(Object.values(state.data.refreshes).some(v=>v.status==='loading')||(state.data.queue||state.data.episodes).some(e=>['queued','downloading'].includes(e.job?.status)));if(active||Date.now()-(state.lastSlowLoad||0)>60000){state.lastSlowLoad=Date.now();load();}}},4000);
document.addEventListener('visibilitychange',()=>{if(!document.hidden)load();});

$('add-playlist').onsubmit=async event=>{event.preventDefault();const b=event.currentTarget.querySelector('button');b.disabled=true;try{const result=await request('playlist',{url:$('playlist-url').value});await load();$('playlist').value=result.id;changed({target:$('playlist')});$('playlist-url').value='';}catch(e){notice(e.message,true);}finally{b.disabled=false;}};

$('show-all').onclick = () => { $('hide-downloaded').checked = false; $('hide-archived').checked = false; $('hide-shorts').checked = false; $('min-length').value = ''; $('max-length').value = ''; $('search').value = ''; changed(); };

let selectedLog;
function showDownloadLog(episode) {
  selectedLog = new URLSearchParams({id:episode.id, podcast:episode.podcast_id || state.podcast || ''});
  $('download-log-episode').textContent = displayTitle(episode);
  $('download-log').showModal();
  refreshDownloadLog();
}

async function refreshDownloadLog() {
  const log = selectedLog, output = $('download-log-output'), refresh = $('refresh-download-log');
  output.textContent = 'Loading download log…';
  refresh.disabled = true;
  try {
    const result = await request('download-log?' + log);
    if (log !== selectedLog) return;
    const lines = result.entries.map(entry => `${new Date(entry.at * 1000).toLocaleString()}  ${entry.level.toUpperCase()}  ${entry.message}`);
    output.textContent = lines.length ? lines.join('\n') : 'No log entries were recorded for this job.';
    output.scrollTop = output.scrollHeight;
  } catch (error) {
    if (log === selectedLog) output.textContent = error.message;
  } finally {
    if (log === selectedLog) refresh.disabled = false;
  }
}
$('refresh-download-log').onclick = refreshDownloadLog;

let retryingFailed = false;
function renderQueue() {
  if (!state.data) return;
  const jobs = (state.data.queue || state.data.episodes).filter(e => e.job);
  const active = jobs.filter(e => ['queued', 'downloading'].includes(e.job.status)).sort((a,b) => (a.job.status === 'downloading' ? 0 : 1) - (b.job.status === 'downloading' ? 0 : 1) || a.job.updated - b.job.updated);
  const failed = jobs.filter(e => e.job.status === 'error').sort((a,b) => b.job.updated - a.job.updated);
  const recent = jobs.filter(e => e.job.status === 'done').sort((a,b) => b.job.updated - a.job.updated).slice(0,20);
  const running = active.filter(e => e.job.status === 'downloading').length;
  $('queue-count').textContent = `(${active.length} active${failed.length ? ` · ${failed.length} failed` : ''})`;
  $('queue-status').textContent = active.length ? `${running} downloading · ${active.length-running} waiting` : 'No downloads waiting.';
  $('queue-retry-controls').hidden = !failed.length && !retryingFailed;
  $('queue-import-cookies').hidden = state.data.youtube_cookies?.configured ||
    !failed.some(e => e.source_label === 'YouTube' && /sign in|log in|login/i.test(e.job.error || ''));
  $('queue-failures').hidden = !failed.length;
  $('queue-failure-count').textContent = `(${failed.length})`;
  const row = (episode, tag, position) => {
    const item = node(tag, undefined, 'queue-item');
    const content = node('div');
    const title = node('div', (episode.podcast_title ? episode.podcast_title + ': ' : '') + displayTitle(episode), 'queue-title'); title.dir = 'auto'; content.append(title);
    const labels = {downloading: 'Downloading…', queued: `Waiting · position ${position}`, done: 'Downloaded', error: 'Failed'};
    content.append(node('span', labels[episode.job.status] || episode.job.status, 'badge'));
    if (episode.job.error) content.append(node('div', episode.job.error, 'job-error'));
    const controls = node('div', undefined, 'queue-actions');
    controls.append(button('View log', () => showDownloadLog(episode)));
    if (episode.audio_url) controls.append(link('Audio ↗', episode.audio_url));
    if (episode.job.status === 'error') controls.append(button('Retry download', () => action('download', {id:episode.id,podcast:episode.podcast_id || state.podcast})));
    item.append(content, controls); return item;
  };
  $('queue-active').replaceChildren(...active.map((episode,i) => row(episode, 'li', i+1)));
  if ($('queue-failures').open) {
    const fragment = document.createDocumentFragment();
    for (const episode of failed) fragment.append(row(episode, 'article'));
    $('queue-failed').replaceChildren(fragment);
  } else {
    $('queue-failed').replaceChildren();
  }
  $('queue-recent').replaceChildren(...recent.map(episode => row(episode, 'article')));
  $('queue-history-count').textContent = `(${recent.length})`;
  $('queue-history').hidden = !recent.length;
}
$('queue-failures').ontoggle = renderQueue;
$('queue-import-cookies').onclick = () => {
  const panel = $('youtube-sign-in');
  panel.open = true;
  $('youtube-cookie-file').focus();
};
$('retry-failed-downloads').onclick = async event => {
  const retry = event.currentTarget;
  const result = $('queue-retry-result');
  retryingFailed = retry.disabled = true;
  state.pending++;
  result.textContent = 'Queueing failed downloads…';
  try {
    const {queued} = await request('retry-failed-downloads', {});
    while (state.loading) await new Promise(resolve => setTimeout(resolve, 30));
    await load();
    result.textContent = queued ? `Queued ${queued} ${queued === 1 ? 'download' : 'downloads'} for retry.` : 'No failed downloads need to be queued.';
  } catch (error) {
    result.textContent = error.message;
  } finally {
    retryingFailed = retry.disabled = false;
    state.pending--;
    renderQueue();
  }
};

function renderLibrary() {
  const cover = $('podcast-cover');
  const artwork = state.data.artwork_url || 'icon-192.png';
  if (cover.dataset.artwork !== artwork) {
    cover.dataset.artwork = artwork;
    cover.src = artwork;
  }
  const channels=state.data.podcasts;
  if(!channels)return;
  $('podcast-library').hidden=false;
  renderCookieStatus();
  const sync=state.data.settings_sync, syncStatus=$('settings-sync-status');
  syncStatus.hidden=!sync?.configured;
  syncStatus.textContent=sync?.error || (sync?.sync_enabled?(sync.pending?'Settings saved locally; GitHub sync pending.':'Persistent settings synced to GitHub.'):'Persistent settings saved.');
  const current=state.data.current_podcast;
  if(!state.podcast)state.podcast=current;
  const select=$('podcast');
  const options=JSON.stringify(channels.map(c=>[c.id,c.title]));
  if(select.dataset.options!==options){
    select.replaceChildren();
    for(const channel of channels){const option=node('option',channel.title);option.value=channel.id;select.append(option);}
    select.dataset.options=options;
  }
  select.value=current;
  const channel=channels.find(c=>c.id===current);
  $('auto-download').checked=!!channel?.auto_download;
  $('exclude-global').checked=!!channel?.excluded_from_global;
  $('exclude-global').disabled=!!channel?.exclusion_locked;
  const youtube = (state.data.source_type || 'youtube') === 'youtube';
  const subscriber = state.data.source_type === 'periscope';
  $('hide-shorts').disabled = !youtube;
  $('hide-shorts').closest('label').hidden = !youtube;
  document.querySelector('details.playlists').hidden = !youtube;
  $('feed').textContent = subscriber ? 'Private feed ↗' : 'Podcast feed ↗';
  const privateReader = !!state.data.private_reader;
  $('feed').referrerPolicy = 'no-referrer';
  $('copy-podcast-feed').textContent = privateReader ? 'Copy private link' : 'Copy';
  $('pocket-casts').hidden = !privateReader;
  if (privateReader) {
    $('feed-help').textContent = 'Paste this link into Pocket Casts search. Anyone with the link can play your downloaded Periscope episodes.';
  } else {
    $('feed-help').textContent = subscriber
      ? 'Periscope audio and RSS require your app login. Shared feeds exclude this subscription.'
      : 'Feeds contain downloaded audio. Adding a channel loads its catalog without downloading its episodes.';
  }
  $('auto-status').textContent=channel?.auto_error?'Automatic check failed: '+channel.auto_error:'New channels start with automatic downloads off. Enabling it watches for new uploads; older episodes stay manual.';
  $('podcast-feed-url').value=new URL(state.data.feed_url, location.href).href;
  $('global-feed-url').value=state.data.global_feed_url;
  const excluded=channels.filter(c=>c.excluded_from_global).map(c=>c.title);
  document.querySelector('label[for="global-feed-url"]').textContent='Global feed: everything except '+(excluded.length?excluded.join(', '):'no excluded sources');
  const sources=$('feed-sources');sources.replaceChildren();
  for(const source of channels){
    if (source.source_type === 'periscope') continue;
    const label=node('label',undefined,'feed-source');
    const check=node('input');check.type='checkbox';check.value=source.id;check.checked=state.feedSources.has(source.id);
    check.onchange=()=>{check.checked?state.feedSources.add(source.id):state.feedSources.delete(source.id);$('create-feed').disabled=!state.feedSources.size;};
    const text=node('span',source.title+' · '+source.downloaded+' downloaded'+(source.loading?' · catalog loading…':''));
    const picture = node('img', undefined, 'source-cover');
    picture.alt = '';
    picture.loading = 'lazy';
    picture.referrerPolicy = 'no-referrer';
    picture.src = source.artwork_url || 'icon-192.png';
    picture.onerror = coverFallback;
    label.append(check,picture,text);sources.append(label);
  }
  $('create-feed').disabled=!state.feedSources.size;
}

let savingCookies = false;
function renderCookieStatus(message) {
  const configured = state.data?.youtube_cookies?.configured;
  $('remove-youtube-cookies').disabled = savingCookies || !configured;
  if (!savingCookies || message) $('youtube-cookies-status').textContent = message || (configured ? 'YouTube cookies are saved on the server.' : 'No YouTube cookies imported.');
}

async function updateYouTubeCookies(remove) {
  const form = $('youtube-cookies-form'), file = $('youtube-cookie-file').files[0], submit = form.querySelector('[type=submit]');
  if (savingCookies || (!remove && !file)) return;
  savingCookies = true;
  renderCookieStatus(remove ? 'Removing cookies…' : 'Importing cookies…');
  submit.disabled = true;
  let message;
  try {
    if (file && !remove && file.size > 64 * 1024) throw Error('Choose a cookie export of at most 64 KB.');
    const result = await request('youtube-cookies', remove ? {remove:true} : {text:await file.text()});
    form.reset();
    if (state.data) state.data.youtube_cookies = result;
    message = result.configured ? 'YouTube cookies saved. Use Retry all failed in Download queue.' : 'YouTube cookies removed.';
    renderQueue();
  } catch (error) {
    message = error.message;
  } finally {
    savingCookies = submit.disabled = false;
    renderCookieStatus(message);
  }
}
$('youtube-cookies-form').onsubmit = event => {event.preventDefault(); updateYouTubeCookies(false);};
$('remove-youtube-cookies').onclick = () => updateYouTubeCookies(true);

function coverFallback(event) {
  const picture = event.currentTarget;
  if (picture.getAttribute('src') !== 'icon-192.png') picture.src = 'icon-192.png';
}
$('podcast-cover').onerror = coverFallback;
async function switchPodcast(identifier) {
  state.podcast=identifier;state.channelToken++;state.page=0;state.selected.clear();state.data=null;state.downloadBaseline=null;state.rebaseDownloads=false;
  $('search').value='';$('playlist').value='uploads';
  $('episodes').replaceChildren(node('p','Loading podcast…','empty'));
  try{localStorage.setItem('podcast-web-source',identifier);}catch{}
  while(state.loading)await new Promise(resolve=>setTimeout(resolve,30));
  await load();
}
$('podcast').onchange=()=>switchPodcast($('podcast').value);
$('auto-download').onchange=async()=>{
  const toggle=$('auto-download'),enabled=toggle.checked;toggle.disabled=true;
  try{await request('auto',{enabled});await load();$('library-status').textContent=enabled?'Automatic downloads enabled for new uploads.':'Automatic downloads disabled.';}
  catch(error){toggle.checked=!enabled;$('library-status').textContent=error.message;}
  finally{toggle.disabled=false;}
};
$('add-podcast').onsubmit=async event=>{
  event.preventDefault();const button=event.currentTarget.querySelector('button');button.disabled=true;button.textContent='Adding…';
  try{const result=await request('podcasts',{url:$('podcast-url').value});$('podcast-url').value='';await switchPodcast(result.id);$('library-status').textContent='Podcast added. Automatic downloads are off.';}
  catch(error){$('library-status').textContent=error.message;}
  finally{button.disabled=false;button.textContent='Add podcast';}
};
$('create-feed').onclick=async()=>{
  const button=$('create-feed');button.disabled=true;
  try{const result=await request('feeds',{podcasts:[...state.feedSources]});$('combined-feed-url').value=result.url;$('combined-feed').hidden=false;$('library-status').textContent='Combined feed created. It updates as episodes are downloaded.';}
  catch(error){$('library-status').textContent=error.message;}
  finally{button.disabled=!state.feedSources.size;}
};
async function copyFeed(id){
  const input=$(id);
  try{await navigator.clipboard.writeText(input.value);$('library-status').textContent='Feed URL copied.';}
  catch{input.focus();input.select();$('library-status').textContent='Select and copy the feed URL.';}
}
$('pocket-casts').onclick = async () => {
  const button = $('pocket-casts');
  try {
    await navigator.clipboard.writeText($('podcast-feed-url').value);
    button.textContent = 'Copied · Paste in Pocket Casts';
    setTimeout(() => { button.textContent = 'Copy for Pocket Casts'; }, 3000);
  } catch {
    $('feed-settings').open = true;
    $('podcast-feed-url').focus();
    $('podcast-feed-url').select();
    $('library-status').textContent = 'Copy the selected private link and paste it into Pocket Casts search.';
  }
};
$('copy-podcast-feed').onclick=()=>copyFeed('podcast-feed-url');
$('copy-combined-feed').onclick=()=>copyFeed('combined-feed-url');
$('copy-global-feed').onclick=()=>copyFeed('global-feed-url');

$('exclude-global').onchange=async()=>{
  const toggle=$('exclude-global'),excluded=toggle.checked;toggle.disabled=true;
  try{await request('global-exclusion',{excluded});await load();$('library-status').textContent=excluded?'Excluded from the global feed. Individual and selected-source feeds still work.':'Included in the global feed.';}
  catch(error){toggle.checked=!excluded;$('library-status').textContent=error.message;}
  finally{toggle.disabled=!!state.data?.podcasts?.find(c=>c.id===state.podcast)?.exclusion_locked;}
};

function renderPlaylistCache() {
  const d=state.data;
  const playlists=d.playlists || [];
  const cached=playlists.filter(p=>Object.hasOwn(d.sources,p.id)).length;
  const loading=playlists.filter(p=>d.refreshes[p.id]?.status==='loading').length;
  const failed=playlists.filter(p=>d.refreshes[p.id]?.status==='error').length;
  $('playlist-cache-status').textContent=playlists.length?`${cached} of ${playlists.length} playlists cached`+(loading?` · ${loading} fetching or waiting`:'')+(failed?` · ${failed} could not refresh`:'')+'. Playlist contents load in the background.':'';
  for(const card of document.querySelectorAll('.playlist-card[data-playlist]')){
    const id=card.dataset.playlist, ready=Object.hasOwn(d.sources,id), status=d.refreshes[id]?.status;
    card.querySelector('.playlist-cache-label').textContent=(ready?`${(d.memberships[id]||[]).length.toLocaleString()} cached episodes`:'Not cached yet')+(status==='loading'?' · fetching or waiting':status==='error'?' · refresh failed':'');
  }
}
