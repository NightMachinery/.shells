// Browser entry point. Bundled by `bun build --target browser` into the file
// the page shell loads.
//
// Nothing here may reach the bun runtime: no `Bun.*`, no `node:*`, and in
// particular never `src/cache.ts`. The page's state is in memory, in
// `localStorage` for the reader's choices, and in IndexedDB for the last known
// boards.
//
// The render is whole-page and idempotent: `render()` derives everything from
// `state`. That is affordable at this size and it removes a whole class of bug
// where a partial update and the model disagree. The one thing it cannot do is
// run every second, because it would destroy a selection in progress and make
// the page unscrollable, so the second-by-second countdowns are patched through
// registered callbacks instead. See `tick()`.
//
// Deriving is not the same as replacing. What the reader is holding onto lives
// on the elements rather than in `state`: a strip's sideways scroll, the page's
// scroll, the focus in a field. So the root's children are reconciled rather
// than swapped, the bar patches itself, and focus is read before anything is
// built and put back afterwards.

import { browserSchedule, syncSchedule } from './page/schedule.ts';
import { healMixedShell } from './page/build.ts';
import { installIcons } from './page/icons.ts';
import { cssCustomProperties } from './colors.ts';
import { normaliseLine } from './filter.ts';
import type { Board, Message } from './model.ts';
import { renderBar, HORIZONS } from './page/bar.ts';
import { boardChrome, closeFilters, renderBoard, viewOf, type BoardContext } from './page/board.ts';
import { callsVersion } from './page/calls.ts';
import { cachedRoutes, destinationNameOf, directRoutes, mergeBoardRoutes, planJobs } from './page/commute.ts';
import { createSwitchingSource, type SwitchingSource } from './page/source.ts';
import { el, selectionInsideBoards, syncChildren } from './page/dom.ts';
import { idbGet, idbSet, STORE_BOARDS } from './page/idb.ts';
import { adoptSharedTranslations, autoTranslate, noticesFor, primeMessageState, renderMessages, resetMessageFilters } from './page/messages.ts';
import { rearm, setOnAlarmsChanged } from './page/notify.ts';
import {
  beginRun,
  endRun,
  markRender,
  markRoutes,
  markRows,
  noteJourneys,
  noteSource,
  notePlanAborted,
  notePlanEnd,
  notePlanQueued,
  notePlanStart,
  publishPlanRunStats,
  publishTiming,
} from './page/timing.ts';
import {
  boardId,
  readDestination,
  readHorizon,
  readProfile,
  readSortByArrival,
  writeDestination,
  writeHorizon,
  writeProfile,
  writeSortByArrival,
  writeView,
} from './page/store.ts';
import type { BoardStatus, ExportedConfig, ExportedProfile, PageState, ProfileData } from './page/types.ts';
import { DEFAULT_EARLY_BUFFER_MINUTES } from './plan.ts';
import { DEFAULT_WALK_WEIGHT } from './config.ts';

/** How often the visible profile is re-fetched, while the tab is looked at. */
const REFRESH_MS = 30_000;
/** How often the relative minute counts are recomputed, with no network traffic. */
const TICK_MS = 1_000;
/** How stale cached data may be before switching to a tab triggers a refresh. */
const STALE_MS = 30_000;

const state: PageState = {
  config: null,
  profileKey: null,
  data: new Map(),
  status: new Map(),
  messages: [],
  inFlight: 0,
  startMode: 'now',
  startMs: Date.now(),
  horizonMinutes: HORIZONS[1] ?? 180,
  lastError: null,
  destinationKey: null,
  sortByArrival: readSortByArrival(),
  earlyBufferMinutes: DEFAULT_EARLY_BUFFER_MINUTES,
  walkWeight: DEFAULT_WALK_WEIGHT,
  routes: new Map(),
  planning: new Map(),
  planInFlight: 0,
};

/** Callbacks the current render registered for the one-second tick. */
let ticks: Array<() => void> = [];

/**
 * The boards drawn last time, so an unchanged board is not drawn again.
 *
 * The page is built around rendering the whole thing from state, which is what
 * makes it impossible for two parts of it to disagree. The cost is that a
 * refresh that changed nothing still replaced every row, and on a phone that is
 * a visible flash twice a minute for no information at all. So a board keeps its
 * DOM when nothing it draws has changed, and the signature below is the whole
 * definition of "changed".
 *
 * The clock is in the signature at minute granularity, because a row's own
 * minute count is patched by the tick but whether it is still catchable, and
 * whether its time is late enough to be reported, are decided per render. One
 * rebuild a minute is the price of those being right.
 */
interface RenderedBoard {
  signature: string;
  node: HTMLElement;
  ticks: Array<() => void>;
}
const renderedBoards = new Map<string, RenderedBoard>();
/** Bumped whenever something outside the board data changes what a board draws. */
let boardEpoch = 0;

/** Everything a board's DOM is derived from, as one string. */
function boardSignature(board: Board, context: BoardContext, view: string): string {
  const departures = board.departures
    .map(
      (dep) =>
        `${dep.stop}|${dep.line}|${dep.planned}|${dep.realtime}|${dep.delayMin}|${dep.cancelled ? 1 : 0}|${dep.platform ?? ''}|${dep.destination}|${dep.realtimeKnown ? 1 : 0}|${dep.sev ? 1 : 0}|${dep.direction}|${dep.arrival?.at ?? ''}`,
    )
    .join(';');
  const status = context.status;
  const statusPart =
    status.kind === 'loading'
      ? `loading|${status.backend ?? ''}|${status.page}`
      : status.kind === 'error'
        ? `error|${status.detail}`
        : status.kind;
  const routes = context.routes;
  const routePart =
    routes === undefined
      ? 'none'
      : `${routes.origin ?? ''}|${[...routes.rows]
          .map(([key, row]) => `${key}:${row.options.map((option) => `${option.exitStop}/${option.arrival}/${option.transfers}/${option.tight ? 1 : 0}`).join('+')}`)
          .join(';')}`;
  return [
    board.title,
    board.backend,
    view,
    departures,
    statusPart,
    routePart,
    context.routesStale ? 1 : 0,
    context.routesAt ?? '',
    context.planning === null ? '' : `${context.planning.position}/${context.planning.done}/${context.planning.total}`,
    context.destinationName,
    context.destinationKey,
    context.walkWeight,
    context.earlyBufferMinutes,
    context.sortByArrival ? 1 : 0,
    context.planned ? 1 : 0,
    context.barBackend,
    Math.floor(context.now / 60_000),
    boardEpoch,
    callsVersion(),
  ].join('\u0001');
}
/** The visible profile's planning run, which the other profiles queue behind. */
let visiblePlan: Promise<void> = Promise.resolve();
/** Backends that answered the visible profile's most recent fetch. */
let backendsUsed: string[] = [];

function currentBoards(): Board[] {
  const key = state.profileKey;
  return key === null ? [] : (state.data.get(key)?.boards ?? []);
}

/**
 * Where this board sits in the run the planner is in the middle of, or null
 * when nothing is being planned. Boards are planned in parallel, so the number
 * is "how many of this profile's planned boards have answered", not "which one
 * is being worked on"; the board's own position among them is what makes the
 * line say something different on each board rather than the same thing four
 * times.
 */
function planningFor(profileKey: string, index: number, boards: Board[]): { position: number; done: number; total: number } | null {
  const progress = state.planning.get(profileKey);
  if (progress === undefined || progress.done >= progress.total) return null;
  const config = state.config;
  const profile = config?.profiles.find((entry) => entry.key === profileKey);
  if (profile === undefined) return null;
  let position = 0;
  for (let candidate = 0; candidate < boards.length; candidate += 1) {
    if (profile.boards[candidate]?.commute !== true) continue;
    position += 1;
    if (candidate === index) return { position, done: progress.done, total: progress.total };
  }
  return null;
}

function statusFor(profileKey: string, index: number): BoardStatus {
  return state.status.get(profileKey)?.[index] ?? { kind: 'idle' };
}

function setStatus(profileKey: string, index: number, status: BoardStatus): void {
  const list = state.status.get(profileKey) ?? [];
  list[index] = status;
  state.status.set(profileKey, list);
}

/**
 * The start instant the boards are fetched for.
 *
 * With `now` this moves with the clock, so a refresh five minutes later asks
 * about five minutes later. With a picked moment it is frozen, which is the
 * whole point of picking one.
 */
function startInstant(): number {
  return state.startMode === 'picked' ? state.startMs : Date.now();
}

// ------------------------------------------------------------------ fetching

/** Where a profile's cached boards live between visits. */
function cacheKey(profileKey: string): string {
  return `boards:${profileKey}`;
}

async function loadCached(profileKey: string): Promise<void> {
  const cached = await idbGet<ProfileData>(STORE_BOARDS, cacheKey(profileKey));
  if (cached === null) return;
  const profile = state.config?.profiles.find((item) => item.key === profileKey);
  if (!profile || profile.boards.length !== cached.boards.length ||
      profile.boards.some((board, index) => board.title !== cached.boards[index]?.title)) return;
  // Only useful while nothing fresher has arrived; a fetch that finished first
  // is by definition better than a cache written before it.
  if (state.data.has(profileKey)) return;
  state.data.set(profileKey, cached);
  render();
}

/**
 * The journeys from the last visit, shown dimmed and dated until fresh ones
 * land. Never allowed to overwrite a plan this session already made, which is
 * by definition newer than anything on disk.
 */
async function loadCachedRoutes(profileKey: string): Promise<void> {
  const restored = await cachedRoutes(profileKey, state.destinationKey);
  if (restored === null || state.routes.has(profileKey)) return;
  state.routes.set(profileKey, restored);
  render();
}

/**
 * Re-plan a profile's opted-in boards from the departures already on screen.
 *
 * Separate from the fetch because the tight-connection window changes the
 * plan without changing the departures, and because the planner's own cache
 * makes an immediate re-plan nearly free: the itineraries are already there
 * and only the filtering of them differs.
 */
/**
 * One planning run per profile, with the next one queued rather than piled on.
 *
 * A journey search takes seconds and the page refreshes every half minute, so
 * without this a slow search is overlapped by the next one, and two runs race
 * to write the same slots. The rule is: one in flight, a refresh that lands
 * during it is remembered as "do it again when this finishes" however many
 * times it lands, and a run whose question has been replaced is cancelled
 * outright rather than left to finish and answer the old question.
 */
interface PlanRun {
  controller: AbortController;
  promise: Promise<void>;
  /** The most recent refresh that arrived mid-flight, answered once at the end. */
  queued: { profile: ExportedProfile; boards: Board[]; startMs: number } | null;
}
const planRuns = new Map<string, PlanRun>();

function replanProfile(
  profileKey: string,
  profile: ExportedProfile,
  boards: Board[],
  startMs: number,
  supersede = false,
): Promise<void> {
  const running = planRuns.get(profileKey);
  if (running !== undefined) {
    if (!supersede) {
      // Same question, newer departures. Note it and let the run finish: the
      // answers already on screen are better than the blank a restart would
      // leave, and the planner's own cache makes the follow-up nearly free.
      running.queued = { profile, boards, startMs };
      notePlanQueued();
      return running.promise;
    }
    // A different question. Whatever this run comes back with would be an
    // answer about somewhere the reader is no longer going, so it is cancelled;
    // what it had already put on screen stays there until the new run replaces
    // it row by row.
    running.controller.abort();
    notePlanAborted();
    running.queued = null;
    planRuns.delete(profileKey);
  }
  const controller = new AbortController();
  const run: PlanRun = { controller, promise: Promise.resolve(), queued: null };
  planRuns.set(profileKey, run);
  run.promise = (async () => {
    try {
      await runPlan(profileKey, profile, boards, startMs, controller.signal);
    } finally {
      if (planRuns.get(profileKey) === run) planRuns.delete(profileKey);
    }
    const queued = run.queued;
    if (queued !== null && !controller.signal.aborted) {
      await replanProfile(profileKey, queued.profile, queued.boards, queued.startMs);
    }
  })();
  return run.promise;
}

async function runPlan(
  profileKey: string,
  profile: ExportedProfile,
  boards: Board[],
  startMs: number,
  signal: AbortSignal,
): Promise<void> {
  const config = state.config;
  if (config === null) return;
  state.planInFlight += 1;
  notePlanStart(profileKey);
  const planStarted = Date.now();
  try {
    const routes = await source.planProfile({
      config,
      signal,
      profileKey,
      profile,
      boards,
      destinationKey: state.destinationKey,
      startMs,
      horizonMinutes: state.horizonMinutes,
      earlyBufferMinutes: state.earlyBufferMinutes,
      walkWeight: state.walkWeight,
      previous: state.routes.get(profileKey),
      onProgress: (done, total) => {
        state.planning.set(profileKey, { done, total });
        if (profileKey === state.profileKey) render();
      },
    });
    // A cancelled run says nothing. Its successor is already on the way, and
    // what is on screen is the answer to the question the reader last asked.
    if (signal.aborted) return;
    // Null means nothing has ever been planned here, not that what was planned
    // is gone: `planProfile` carries the previous answers forward itself.
    if (routes !== null) state.routes.set(profileKey, routes);
    if (profileKey === state.profileKey) {
      markRoutes(Date.now() - planStarted, routes?.boards.size ?? 0, targetCount(profile, state.destinationKey));
      endRun();
    }
  } finally {
    state.planInFlight -= 1;
    notePlanEnd(profileKey);
    state.planning.delete(profileKey);
  }
  render();
}

/** Re-plan whatever is on screen now, for a change that does not need a fetch. */
function replanVisible(): void {
  const config = state.config;
  const profileKey = state.profileKey;
  if (config === null || profileKey === null) return;
  const profile = config.profiles.find((entry) => entry.key === profileKey);
  const data = state.data.get(profileKey);
  if (profile === undefined || data === undefined) return;
  // Superseding: the question itself changed, so an answer in flight is about
  // the wrong place or the wrong window.
  void replanProfile(profileKey, profile, data.boards, data.startMs, true);
}

/**
 * Where the data comes from, which is not decided here and not decided once.
 *
 * The page probes for a planning server at startup and uses it when there is
 * one; the same bytes are served from a host that has no server, and there the
 * page does the work itself exactly as it always has. See `page/source.ts`.
 */
const source: SwitchingSource = createSwitchingSource({
  onNote: (note) => noteSource(note.kind, note.ageMs, { stale: note.stale, serverMs: note.serverMs, wallMs: note.wallMs }),
  onJourneys: noteJourneys,
});

/**
 * How long after a stale server answer the page asks again.
 *
 * A stale answer is handed over at once with a fresh one being fetched behind
 * it; a few seconds later the fresh one is usually there. Asked once, not until
 * it is fresh: the refresh timer is thirty seconds behind it anyway.
 */
const STALE_REASK_MS = 5_000;

async function refreshProfile(profileKey: string, force = false, reask = false): Promise<void> {
  const config = state.config;
  if (config === null) return;
  const profile = config.profiles.find((entry) => entry.key === profileKey);
  if (profile === undefined) return;

  const startMs = startInstant();
  const { startMode, horizonMinutes } = state;
  // A slow prefetch must not replace the evening the reader just selected.
  const current = () => state.startMode === startMode && state.horizonMinutes === horizonMinutes &&
    (startMode === 'now' || startMs === state.startMs);
  const existing = state.data.get(profileKey);
  if (
    !force &&
    existing !== undefined &&
    Date.now() - existing.fetchedAtMs < STALE_MS &&
    existing.horizonMinutes === horizonMinutes &&
    (startMode === 'now' ? Math.abs(existing.startMs - startMs) < STALE_MS : existing.startMs === startMs)
  ) {
    return;
  }

  state.inFlight += 1;
  // Only the profile on screen is timed. A prefetch in the background competes
  // for the same connection but nobody is waiting for it, so folding it into
  // the same numbers would describe a wait that nobody had.
  if (profileKey === state.profileKey) beginRun(profileKey);
  render();
  try {
    const result = await source.fetchProfile({
      config,
      profile,
      startMs,
      horizonMinutes: state.horizonMinutes,
      onStatus: (index, status) => {
        if (current()) setStatus(profileKey, index, status);
        if (profileKey === state.profileKey) render();
      },
      // Not gated on this fetch's profile. The lookups are configured by
      // whichever profile fetched last, and the other profiles are prefetched
      // right after the visible one, so a hook bound to "my profile is the
      // visible one" belonged to a hidden profile by the time any sheet was
      // opened, and an answer that had landed was not drawn until something
      // else happened to redraw the board. A redraw that changes nothing is
      // cheap: every unchanged board keeps its DOM.
      onCallsLoaded: () => render(),
    });
    if (!current()) return;
    const data: ProfileData = {
      boards: result.boards,
      fetchedAtMs: Date.now(),
      startMs,
      horizonMinutes: state.horizonMinutes,
    };
    state.data.set(profileKey, data);
    if (profileKey === state.profileKey) {
      markRows();
      backendsUsed = result.backends;
      state.lastError = null;
      rearm(result.boards, Date.now());
      // The boards decide which notices are relevant, so new boards may mean
      // notices that have not been looked up or translated yet.
      void translateVisibleNotices();
      if (result.stale === true && !reask) {
        window.setTimeout(() => void refreshProfile(profileKey, true, true), STALE_REASK_MS);
      }
    }
    void idbSet(STORE_BOARDS, cacheKey(profileKey), data);

    // The plan comes after the departures and never blocks them: a board that
    // cannot be planned is still a board, and the journey planner is a slower
    // and heavier service than the departure feed.
    //
    // The visible profile plans at once and the others queue behind it. Boards
    // within one profile are planned all at once, so the queue is one profile
    // deep, not one board deep: what it buys is that a background tab cannot
    // put four journey searches in front of the one the reader is looking at.
    if (profileKey === state.profileKey) {
      visiblePlan = replanProfile(profileKey, profile, result.boards, startMs);
    } else {
      const wait = visiblePlan;
      void wait.then(() => {
        if (current() && state.data.get(profileKey) === data) return replanProfile(profileKey, profile, result.boards, startMs);
      });
    }
  } catch (error) {
    // The last good boards stay on screen; the bar says the refresh failed and
    // the age keeps counting up, which together are more useful than a blank.
    if (current() && profileKey === state.profileKey) state.lastError = error instanceof Error ? error.message : String(error);
  } finally {
    state.inFlight -= 1;
    render();
  }
}

async function refreshMessages(): Promise<void> {
  const config = state.config;
  if (config === null) return;
  try {
    const messages: Message[] = await source.fetchMessages(config);
    state.messages = messages;
    // The source goes in because the panel asks the planning server what the
    // other readers have already translated. With no server there is nothing to
    // ask and the panel behaves as it always did.
    await primeMessageState(messages, source);
    await translateVisibleNotices();
  } catch {
    /* a missing disruption list is not worth failing the render over */
  }
}

/**
 * Bring translations for the notices on screen: the store's first, then the
 * device's own for whatever the store did not have.
 *
 * Only the notices the panel shows. The feed carries every notice in the
 * network, a few hundred of them, and a profile's lines are named in a handful;
 * working through all of them is what once sent a lookup too long for the
 * server to read and then a translation offer per notice until the server
 * refused them. Called whenever what is on screen may have changed, and cheap
 * when it has not: both steps skip what they have already done.
 */
async function translateVisibleNotices(): Promise<void> {
  const config = state.config;
  if (config === null || state.messages.length === 0) return;
  const notices = noticesFor(state.messages, relevantLines(config));
  await adoptSharedTranslations(notices);
  render();
  // Not awaited: the first translation may have to download a language pack,
  // and the notices are readable in the meantime.
  void autoTranslate(notices, render);
}

// ------------------------------------------------------------------- render

/**
 * The lines a disruption notice has to name to be worth showing.
 *
 * Both what the profile pins and what its boards are actually showing right now.
 * The configured labels alone are not enough: a board filtered by category
 * rather than by line pins nothing, so a profile made of rapid-transit boards
 * would have matched no notice at all, which is exactly the profile where a
 * notice matters most. Taking the lines off the fetched rows makes the rule
 * "notices about lines you can see", which is what a reader means.
 */
function relevantLines(config: ExportedConfig): Set<string> {
  const profile = config.profiles.find((entry) => entry.key === state.profileKey);
  const lines = new Set<string>();
  for (const board of profile?.boards ?? []) for (const line of board.lines ?? []) lines.add(normaliseLine(line));
  for (const board of currentBoards()) for (const dep of board.departures) lines.add(normaliseLine(dep.line));
  return lines;
}

/**
 * Where a profile plans towards when the reader has not said.
 *
 * From anywhere that is not work you are going to work, and from work you are
 * going to whichever home the configuration calls the default one. That covers
 * the journey people actually repeat; anything else is a choice they make in the
 * picker. A configuration with no places gets no commute view at all, which is
 * the right answer rather than an error, since the feature needs a coordinate.
 */
function defaultDestination(config: ExportedConfig, profileKey: string): string | null {
  // Only the doorsteps. A stop place is somewhere the reader goes now and then,
  // on purpose, by picking it; making one the default would answer a question
  // nobody asked, every day, until they noticed.
  const places = new Set((config.places ?? []).filter((place) => place.stop === null).map((place) => place.name));
  if (places.size === 0) return null;
  if (profileKey !== 'work' && places.has('work')) return 'work';
  const home = config.defaults.home;
  if (profileKey === 'work' && home !== null && places.has(home)) return home;
  for (const place of places) if (place !== profileKey) return place;
  return null;
}

function applyDestination(config: ExportedConfig, profileKey: string): void {
  const stored = readDestination(profileKey);
  const places = new Set((config.places ?? []).map((place) => place.name));
  state.destinationKey = stored !== null && places.has(stored) ? stored : defaultDestination(config, profileKey);
}

function selectProfile(key: string): void {
  if (state.profileKey === key) return;
  state.profileKey = key;
  writeProfile(key);
  if (state.config !== null) applyDestination(state.config, key);
  resetMessageFilters();
  closeFilters();
  render();
  // Cached boards first, so the tab switch is instant, then a refresh if what
  // we had is older than a glance.
  void loadCachedRoutes(key);
  void loadCached(key).then(() => {
    // Another profile names other lines. The cached boards are enough to know
    // which, so the notices for them need not wait for the fresh fetch.
    void translateVisibleNotices();
    return refreshProfile(key);
  });
}

/** How many distinct places this profile's boards plan towards, for the timing line. */
function targetCount(profile: ExportedProfile, picked: string | null): number {
  const keys = new Set<string>();
  for (const board of profile.boards) {
    if (!board.commute) continue;
    const key = board.destination ?? picked;
    if (key !== null) keys.add(key);
  }
  return keys.size;
}

function render(): void {
  const renderStarted = performance.now();
  const app = document.getElementById('app');
  if (app === null) return;
  // Where the keyboard was, read before anything is built.
  //
  // A board whose departures changed is redrawn, and a popover opened from it
  // is moved into the new board: the element survives, but the moment it
  // spends outside the document blurs whatever inside it had focus, and that
  // happens while the new nodes are being assembled, well before they are put
  // on screen. The reader was typing a number into it. Restoring focus at the
  // end is the only way to keep it, because focus does not follow a node
  // through a re-parent, and `preventScroll` because a refocus that scrolled
  // to reach the element would take away the other thing the reader owns.
  const focused = document.activeElement as HTMLElement | null;
  const caret =
    focused instanceof HTMLInputElement && focused.selectionStart !== null
      ? { start: focused.selectionStart, end: focused.selectionEnd }
      : null;
  const config = state.config;
  ticks = [];

  if (config === null) {
    app.replaceChildren(el('p', 'empty', 'loading configuration'));
    return;
  }

  const now = state.startMode === 'picked' ? state.startMs : Date.now();
  const profileKey = state.profileKey;
  const boards = currentBoards();
  const data = profileKey === null ? undefined : state.data.get(profileKey);
  const nodes: Node[] = [];

  nodes.push(
    renderBar({
      state,
      config,
      boards,
      now,
      backends: backendsUsed,
      ageSeconds: data === undefined ? null : Math.max(0, Math.round((Date.now() - data.fetchedAtMs) / 1000)),
      onProfile: selectProfile,
      onHorizon: (minutes) => {
        state.horizonMinutes = minutes;
        writeHorizon(minutes);
        render();
        if (profileKey !== null) void refreshProfile(profileKey, true);
      },
      onStart: (mode, ms) => {
        state.startMode = mode;
        state.startMs = ms;
        render();
        if (profileKey !== null) void refreshProfile(profileKey, true);
      },
      onRefresh: () => {
        if (profileKey !== null) void refreshProfile(profileKey, true);
        void refreshMessages();
      },
      onDestination: (key) => {
        state.destinationKey = key;
        if (profileKey !== null) writeDestination(profileKey, key);
        render();
        if (profileKey !== null) void refreshProfile(profileKey, true);
      },
      onSort: (value) => {
        state.sortByArrival = value;
        writeSortByArrival(value);
        render();
      },
      ticks,
    }),
  );

  const disruptions = renderMessages(state.messages, relevantLines(config), render);
  if (disruptions !== null) nodes.push(disruptions);

  if (profileKey !== null) {
    const barBackend = backendsUsed.length === 1 ? (backendsUsed[0] ?? '') : '';
    const routes = state.routes.get(profileKey);
    const exported = config.profiles.find((entry) => entry.key === profileKey);
    // Display matched rides with the departures, even while other boards
    // are still waiting for the remote journey search.
    const jobs = exported && boards.some((b) => b.arriveAt)
      ? planJobs({ config, profile: exported, boards, destinationKey: state.destinationKey }) : [];
    boards.forEach((board, index) => {
      // A board may fix where its journeys end, and then the picker does not
      // apply to it and the board says where it is going itself.
      const fixed = exported?.boards[index]?.destination ?? null;
      const destinationKey = fixed ?? state.destinationKey;
      const job = jobs.find((entry) => entry.index === index);
      const direct = job && directRoutes(job);
      const searched = routes?.boards.get(index);
      const matched = searched?.destinationKey === destinationKey ? searched : undefined;
      const boardRoutes = direct && matched
        ? mergeBoardRoutes(matched, direct, data?.fetchedAtMs ?? Date.now())
        : direct ?? matched;
      const context: BoardContext = {
        profileKey,
        index,
        now,
        timezone: config.defaults.timezone,
        status: statusFor(profileKey, index),
        planned: state.startMode === 'picked',
        barBackend,
        onChange: render,
        onRetry: () => void refreshProfile(profileKey, true),
        sortByArrival: state.sortByArrival,
        earlyBufferMinutes: state.earlyBufferMinutes,
        onEarlyBuffer: (minutes) => {
          if (minutes === state.earlyBufferMinutes) return;
          state.earlyBufferMinutes = minutes;
          render();
          replanVisible();
        },
        ...(boardRoutes ? { routes: boardRoutes } : {}),
        routesStale: !direct && routes !== undefined && routes.stale,
        routesAt: (direct ? data?.fetchedAtMs : routes?.at) ?? null,
        destinationName: destinationNameOf(config, destinationKey),
        destinationKey: destinationKey ?? '',
        destinationFixed: fixed !== null,
        planning: direct && board.departures.every((dep) => dep.cancelled || dep.arrival)
          ? null : planningFor(profileKey, index, boards),
        walkWeight: state.walkWeight,
        onWalkWeight: (value) => {
          if (value === state.walkWeight) return;
          state.walkWeight = value;
          render();
          replanVisible();
        },
        ticks: [],
      };
      const signature = boardSignature(board, context, boardChrome(profileKey, board, boardRoutes !== undefined));
      const id = `${profileKey}|${index}|${board.title}`;
      const drawn = renderedBoards.get(id);
      if (drawn !== undefined && drawn.signature === signature) {
        // Nothing this board draws has changed, so it keeps the DOM it has,
        // including any sheet opened from it and any text selection inside it.
        ticks.push(...drawn.ticks);
        nodes.push(drawn.node);
        return;
      }
      const node = renderBoard(board, context);
      renderedBoards.set(id, { signature, node, ticks: context.ticks });
      ticks.push(...context.ticks);
      nodes.push(node);
    });
    if (boards.length === 0) nodes.push(el('p', 'empty', state.inFlight > 0 ? 'loading departures' : 'no departures yet'));
  }

  syncChildren(app, nodes);
  if (focused !== null && focused !== document.body && focused !== document.activeElement && focused.isConnected) {
    focused.focus({ preventScroll: true });
    if (caret !== null && focused instanceof HTMLInputElement) {
      try {
        focused.setSelectionRange(caret.start, caret.end);
      } catch {
        // A number or checkbox input has no selection to restore.
      }
    }
  }
  markRender(performance.now() - renderStarted);
}

/**
 * The one-second update. It patches the text of the minute counts and the
 * freshness label and touches nothing else, because a full render every second
 * would drop a selection in progress and fight the reader for the scroll
 * position. While a selection is live inside a board it does not even do that.
 */
function tick(): void {
  if (selectionInsideBoards()) return;
  for (const patch of ticks) patch();
}

// ------------------------------------------------------------------ keyboard

function isTyping(target: EventTarget | null): boolean {
  const node = target as HTMLElement | null;
  if (node === null) return false;
  const tag = node.tagName;
  return tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT' || node.isContentEditable;
}

function stepHorizon(direction: -1 | 1): void {
  const index = HORIZONS.indexOf(state.horizonMinutes);
  const next = HORIZONS[Math.min(HORIZONS.length - 1, Math.max(0, (index === -1 ? 1 : index) + direction))];
  if (next === undefined || next === state.horizonMinutes) return;
  state.horizonMinutes = next;
  writeHorizon(next);
  render();
  if (state.profileKey !== null) void refreshProfile(state.profileKey, true);
}

function installKeys(): void {
  document.addEventListener('keydown', (event) => {
    if (isTyping(event.target) || event.metaKey || event.ctrlKey || event.altKey) return;
    const config = state.config;
    if (config === null) return;

    if (/^[1-9]$/.test(event.key)) {
      const profile = config.profiles[Number.parseInt(event.key, 10) - 1];
      if (profile !== undefined) {
        event.preventDefault();
        selectProfile(profile.key);
      }
      return;
    }
    if (event.key === 'r') {
      event.preventDefault();
      if (state.profileKey !== null) void refreshProfile(state.profileKey, true);
      void refreshMessages();
      return;
    }
    if (event.key === '[') {
      event.preventDefault();
      stepHorizon(-1);
      return;
    }
    if (event.key === ']') {
      event.preventDefault();
      stepHorizon(1);
      return;
    }
    if (event.key === 'f') {
      // The board the reader is looking at, which is the one under the top of
      // the viewport, and the first one otherwise.
      const profileKey = state.profileKey;
      const boards = currentBoards();
      if (profileKey === null || boards.length === 0) return;
      event.preventDefault();
      let index = 0;
      for (let candidate = 0; candidate < boards.length; candidate += 1) {
        const node = document.getElementById(`board-${candidate}`);
        if (node !== null && node.getBoundingClientRect().bottom > 120) {
          index = candidate;
          break;
        }
      }
      const board = boards[index];
      if (board === undefined) return;
      const id = boardId(profileKey, board.title);
      writeView(id, viewOf(profileKey, board, state.routes.get(profileKey)?.boards.has(index) === true) === 'full' ? 'integrated' : 'full');
      render();
    }
  });
}

// ---------------------------------------------------------------------- boot

function injectColors(): void {
  const style = document.createElement('style');
  style.textContent = cssCustomProperties();
  document.head.append(style);
}

/**
 * Register the service worker, which is what makes the installed app open to
 * its own shell instead of the browser's offline page. The boards it shows at
 * that moment come from IndexedDB, not from the worker's cache: the shell is
 * static and cacheable, the departures are not.
 */
function installServiceWorker(): void {
  if (!('serviceWorker' in navigator)) return;
  // A page nothing was controlling is a first visit. The worker taking charge
  // then is not a new version arriving, it is the first one, and offering to
  // reload for it would be a prompt with nothing behind it.
  const hadController = navigator.serviceWorker.controller !== null;
  window.addEventListener('load', () => {
    void navigator.serviceWorker
      .register('sw.js')
      .then((registration) => {
        // Asked for on every open rather than left to the browser, which checks
        // on a schedule measured in hours. An installed app is opened for ten
        // seconds at a bus stop, so "it will notice eventually" means the reader
        // sees a version that is gone and has no way to tell.
        void registration.update().catch(() => undefined);
        registration.addEventListener('updatefound', () => {
          const installing = registration.installing;
          if (installing === null) return;
          installing.addEventListener('statechange', () => {
            if (installing.state === 'installed' && hadController) offerReload();
          });
        });
      })
      .catch(() => {
        // An unregistrable worker costs the page nothing; it just means no
        // offline shell. Not worth a message to the reader.
      });
    if (hadController) {
      navigator.serviceWorker.addEventListener('controllerchange', () => offerReload());
    }
  });
}

/**
 * Offer the reader the new version, rather than taking it.
 *
 * The worker claims the page as soon as it activates, but the HTML and the
 * script already running came from the old one, so the page is a mixture until
 * it reloads. Reloading underneath somebody reading a departure time is worse
 * than being one version behind for another few seconds, so this asks. It is
 * the only thing on this page that interrupts, which is why it is one line and
 * why tapping anywhere on it is the answer.
 */
function offerReload(): void {
  if (document.querySelector('.update-toast') !== null) return;
  const toast = el('button', 'update-toast', 'new version, tap to reload');
  toast.setAttribute('type', 'button');
  toast.addEventListener('click', () => window.location.reload());
  document.body.append(toast);
}

async function boot(): Promise<void> {
  // Before anything is drawn, because the thing being checked for is a page
  // that would be drawn wrong: a script from one build laying out a shell from
  // another. If it reloads, nothing below this line is worth doing.
  if (healMixedShell()) return;
  injectColors();
  installIcons();
  publishTiming();
  publishPlanRunStats();
  installServiceWorker();
  setOnAlarmsChanged(() => {
    // A reminder is drawn on the row it belongs to, and nothing else in the
    // signature knows about it.
    boardEpoch += 1;
    render();
  });
  render();

  // Alongside the configuration rather than before it, because both are one
  // round trip to the same host and waiting for them in turn would cost the
  // first paint the slower of the two twice. The probe carries its own short
  // deadline, so the worst case here is the configuration fetch plus nothing.
  const probing = source.probe();

  try {
    const scheduleUrl = 'data/mvg.json.gz';
    const [response, schedule, sourceKind] = await Promise.all([
      fetch('data/config.json', { headers: { Accept: 'application/json' } }),
      scheduleUrl.includes('?v=') ? browserSchedule(scheduleUrl) : undefined,
      probing,
    ]);
    if (!response.ok) throw new Error(`config.json: HTTP ${response.status}`);
    const config = (await response.json()) as ExportedConfig;
    if (schedule) config.schedule = schedule;
    if (sourceKind === 'server' && scheduleUrl.includes('?v=')) void syncSchedule(scheduleUrl, config);
    state.config = config;
    state.horizonMinutes = readHorizon() ?? config.defaults.horizon_minutes;
    state.walkWeight = config.defaults.walk_weight ?? DEFAULT_WALK_WEIGHT;
    const stored = readProfile();
    const known = config.profiles.some((profile) => profile.key === stored);
    // Tabs are exactly the configured profiles, in config order. No profile key
    // is special-cased; the first one is simply the first one.
    state.profileKey = known && stored !== null ? stored : (config.profiles[0]?.key ?? null);
    if (state.profileKey !== null) applyDestination(config, state.profileKey);
  } catch (error) {
    const app = document.getElementById('app');
    if (app !== null) {
      app.replaceChildren(el('p', 'empty', `could not load configuration: ${error instanceof Error ? error.message : String(error)}`));
    }
    return;
  }

  installKeys();

  // Which optional slots a row carries depends on how wide the screen is, and
  // a phone changes width when it is turned over. Nothing else here reacts to
  // a resize, because the layout is otherwise CSS's business.
  if (typeof window.matchMedia === 'function') {
    window.matchMedia('(max-width: 480px)').addEventListener('change', () => render());
  }

  render();

  // The cache for every profile, so a tab switch is never a blank screen. It is
  // deliberately not awaited: a storage layer that never answers, which is what
  // a blocked or evicted origin looks like, must not be able to hold up the
  // network fetch that is the real source of truth.
  const config = state.config;
  for (const profile of config.profiles) void loadCached(profile.key);
  // The journeys from the last visit, dimmed and dated, so the commute slots are
  // not empty for the second and a half a fresh plan takes.
  if (state.profileKey !== null) void loadCachedRoutes(state.profileKey);

  // The visible profile first, then the others: a prefetch is worth doing but
  // never at the cost of the tab the reader is actually on.
  if (state.profileKey !== null) await refreshProfile(state.profileKey, true);
  void refreshMessages();
  for (const profile of config.profiles) {
    if (profile.key !== state.profileKey) void refreshProfile(profile.key, true);
  }

  // Refresh only while the document is visible: a phone left in a pocket should
  // not keep hitting a free API all day.
  setInterval(() => {
    if (document.visibilityState !== 'visible') return;
    if (state.profileKey !== null) void refreshProfile(state.profileKey, true);
  }, REFRESH_MS);
  document.addEventListener('visibilitychange', () => {
    if (document.visibilityState !== 'visible') return;
    if (state.profileKey !== null) void refreshProfile(state.profileKey);
  });
  setInterval(tick, TICK_MS);
}

void boot();
