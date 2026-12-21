import { icon } from './icons.ts';
import { buildLabel } from './build.ts';
import { describe, describeBoards, lastRun } from './timing.ts';
import { arriveLabel, byArrival } from '../arrive.ts';
import { catchableOnBoard, describeWalk, normaliseLine, walkMinutesFor } from '../filter.ts';
import type { Board, Departure } from '../model.ts';
import { handoffFor, routeUrl, type RouteHandoff } from '../route-link.ts';
import { openRouteOverlay, standalone } from './route-overlay.ts';
import type { RouteOption } from '../plan.ts';
import {
  button,
  clockTime,
  compact,
  countdownLabel,
  el,
  exactCountdown,
  fitCountdown,
  formatCountdown,
  minutesUntil,
  slot,
  timeLabel,
  timeNode,
} from './dom.ts';
import { destinationBadges, type DestinationBadge } from './badges.ts';
import { alternativeLine, journeySummary, lineBadge, renderJourney, slotHead } from './journey.ts';
import { attachTip } from './tip.ts';
import { alarmMarker, attachLongPress, openAlarmPopup } from './notify.ts';
import { stopTagOf } from './data.ts';
import { groupPlatform, platformOf } from './platform.ts';
import { sameStopArea } from '../plan.ts';
import type { TripCall } from '../trip.ts';
import { callsExpanded, expandCalls, onwardCalls, peekCalls, type CallsGap } from './calls.ts';
import { arrivalOf, ROUTE_AGEING_MS, rowKey, usualExits, type BoardRoutes } from './commute.ts';
import { boardId, filterKey, readHidden, readView, writeHidden, writeView } from './store.ts';
import type { BoardStatus, BoardView } from './types.ts';

// One board on the page: its header, its three view states, its filter, and the
// two ways it can draw its departures.

/**
 * How many onward calls a sheet names before it offers the rest behind a tap.
 *
 * Three, because the sheet is opened to decide which train to get on and the
 * journey is that decision; the calls are context for it. Eight of them, which
 * is what this was, is a screen's worth of context sitting between the reader
 * and the answer, and on a phone it pushed the journey off the bottom of the
 * sheet. Three name the next places the run reaches, which is enough to
 * recognise the direction, and the rest is one tap away.
 */
const SHEET_CALLS = 3;

/**
 * How many a short hint beside a destination names.
 *
 * Two, because the slot is one line on a phone and the hint is there to
 * separate two regional services that both end up somewhere far away, which the
 * first call or two already does.
 */
const HINT_CALLS = 2;

/** How many destinations a strip row names before it gives up and says "and more". */
const STRIP_DESTINATIONS = 2;

export interface BoardContext {
  profileKey: string;
  index: number;
  now: number;
  timezone: string;
  status: BoardStatus;
  /** True while the page is showing a picked moment rather than the present. */
  planned: boolean;
  /** The backend named in the sticky bar; a board only names its own when it differs. */
  barBackend: string;
  onChange: () => void;
  onRetry: () => void;
  /** Journeys from this board to the chosen destination, keyed by row. */
  routes?: BoardRoutes;
  /** True while the journeys came from the cache and nothing fresh has landed. */
  routesStale: boolean;
  /** When the journeys on screen were planned, epoch ms; null when there are none. */
  routesAt: number | null;
  /** What the destination is called, for the journey slot and its tooltip. */
  destinationName: string;
  /** The place key it is, so the expanded page can plan the same journey again. */
  destinationKey: string;
  /** True when the board itself names where its journeys end, not the picker. */
  destinationFixed?: boolean;
  /** Where this board sits in a planning run, or null when none is running. */
  planning: { position: number; done: number; total: number } | null;
  /** What a walked minute costs in ridden minutes, shown in the filter popover. */
  walkWeight: number;
  /** Called when the reader changes that; re-plans rather than re-fetches. */
  onWalkWeight: (value: number) => void;
  /** Whether this board's rows are ordered by arrival rather than departure. */
  sortByArrival: boolean;
  /** The current tight-connection window, shown in the filter of a planned board. */
  earlyBufferMinutes: number;
  /** Called when the reader moves that window; re-plans rather than re-fetches. */
  onEarlyBuffer: (minutes: number) => void;
  /** Registered by rows that need their text patched on the one-second tick. */
  ticks: Array<() => void>;
}

/** The next view in the cycle a header click walks through. */
function nextView(view: BoardView): BoardView {
  if (view === 'integrated') return 'full';
  if (view === 'full') return 'collapsed';
  return 'integrated';
}

/**
 * Everything about a board that lives outside its data: which view it is in,
 * which lines are hidden, whether its filter popover is open, and whether the
 * viewport is narrow enough to drop a column.
 *
 * Exported so the page can tell an unchanged board from a changed one without
 * knowing where any of that is kept, which is here and in local storage.
 */
export function boardChrome(profileKey: string, board: Board, commuting: boolean): string {
  const id = boardId(profileKey, board.title);
  return `${viewOf(profileKey, board, commuting)}|${[...readHidden(id)].sort().join(',')}|${openFilter === id ? 1 : 0}|${narrowViewport() ? 1 : 0}`;
}

export function viewOf(profileKey: string, board: Board, commuting = false): BoardView {
  // A board being planned opens as rows, because the answer the commute view
  // exists to give lives in a row's own slot and would be invisible in a strip.
  // A stored choice still wins: the reader asked for that one.
  // A board with a far stop likewise: its answer is the arrival on each row, and
  // a strip of departure times has nowhere to put it.
  return readView(boardId(profileKey, board.title)) ?? (commuting || board.arriveAt !== undefined ? 'full' : 'integrated');
}

/**
 * The rows a board is currently showing, after its own line filter.
 *
 * Exported because the sticky bar's "next in N" summary has to agree with what
 * the board shows. A chip that promised a departure the board is hiding would
 * be worse than no chip at all.
 */
export function visibleRows(profileKey: string, board: Board): Departure[] {
  const hidden = readHidden(boardId(profileKey, board.title));
  if (hidden.size === 0) return board.departures;
  return board.departures.filter((dep) => !hidden.has(filterKey(dep.stop, normaliseLine(dep.line))));
}

/**
 * The countdown spelled out, for the two places that have room for it.
 *
 * Null whenever the headline on the row already says the same thing, which is
 * every departure inside ten hours. Past that the headline rounds to whole
 * hours to stay legible in a column two digits wide, and this is where the
 * minutes it dropped go: a reader who wonders what "12h" stands for finds the
 * answer in the same place everything else about the departure is.
 */
function roundedAway(dep: Departure, now: number): string | null {
  const minutes = minutesUntil(dep.realtime, now);
  const exact = exactCountdown(minutes);
  return exact === formatCountdown(minutes) ? null : exact;
}

/**
 * A time, with its planned time behind it when the two differ.
 *
 * The expected time is the headline because it is the one a rider acts on, and
 * the planned time is kept because a departure that is eleven minutes late is a
 * different thing from one that was always scheduled for then, and only the
 * pair says which. Delay and cancellation are carried by weight and by a struck
 * line as well as by colour, so the distinction survives a monochrome screen
 * and a reader who does not distinguish red from green.
 */
function timeGroup(dep: Departure, context: BoardContext): HTMLElement {
  const timezone = context.timezone;
  const referenceMs = context.now;
  const wrap = el('span', `times${dep.cancelled ? ' cancelled' : ''}`);
  const late = dep.delayMin > 0;
  const early = dep.delayMin < 0;
  const main = timeNode(dep.realtime, referenceMs, timezone, `time-main${late ? ' late' : ''}${early ? ' early' : ''}`);
  wrap.append(main);
  if (dep.delayMin !== 0) wrap.append(el('span', 'time-planned', `(${clockTime(dep.planned, timezone)})`));
  // Hover only. On a touch screen the whole row is one tap target and opens the
  // sheet, so a tip here as well would be two answers competing for one tap.
  attachTip(wrap, () => departureTip(dep, context), {
    label: departureLabel(dep, timezone, referenceMs),
    tapOpens: false,
  });
  return wrap;
}

/** What a time says in plain text: the timetable, the delay, where it is going. */
function departureLabel(dep: Departure, timezone: string, referenceMs: number): string {
  const parts = [dep.destination, `planned ${timeLabel(dep.planned, referenceMs, timezone)}`];
  parts.push(dep.delayMin === 0 ? 'on time' : `${dep.delayMin > 0 ? '+' : ''}${dep.delayMin} min`);
  const platform = platformOf(dep);
  if (platform !== null) parts.push(`platform ${platform}`);
  if (dep.cancelled) parts.push('cancelled');
  return parts.join(' · ');
}

/** The same, as the tooltip everything on this page uses. */
function departureTip(dep: Departure, context: BoardContext): HTMLElement {
  const timezone = context.timezone;
  const referenceMs = context.now;
  const body = el('div', 'tip-body');
  const head = el('div', 'tip-head');
  head.append(lineBadge(dep));
  head.append(el('span', 'tip-title', dep.destination));
  body.append(head);

  const rows = el('dl', 'tip-rows');
  const row = (term: string, value: Node | string): void => {
    rows.append(el('dt', undefined, term));
    const dd = el('dd');
    if (typeof value === 'string') dd.textContent = value;
    else dd.append(value);
    rows.append(dd);
  };
  row('planned', timeNode(dep.planned, referenceMs, timezone));
  row('expected', timeNode(dep.realtime, referenceMs, timezone));
  row('delay', dep.delayMin === 0 ? 'on time' : `${dep.delayMin > 0 ? '+' : ''}${dep.delayMin} min`);
  const platform = platformOf(dep);
  if (platform !== null) row('platform', platform);
  const exact = roundedAway(dep, referenceMs);
  if (exact !== null) row('in', exact);
  body.append(rows);
  const hint = viaHint(dep, context, SHEET_CALLS);
  if (hint !== null) body.append(el('p', 'tip-next', hint));
  if (dep.viaUnverified === true) {
    // This board keeps only the departures whose vehicle still calls at a place,
    // and this one could not be checked against it. Saying so is the honest
    // report: hiding what cannot be verified teaches a reader to distrust the
    // board, and keeping it silently teaches them to distrust the filter.
    body.append(
      el(
        'p',
        'tip-note',
        'Direction unverified: this run could not be checked against the route this board asks for, so it is shown on its direction letter alone.',
      ),
    );
  }
  if (dep.cancelled) body.append(el('p', 'tip-warning', 'This departure is cancelled.'));
  if (dep.sev) body.append(el('p', 'tip-note', 'A replacement service, not the usual vehicle.'));
  return body;
}

/** Which optional columns this board's rows have anything to put in. */
interface Columns {
  connection: boolean;
  route: boolean;
  /** The time each row's vehicle reaches the board's far stop. */
  arrival: boolean;
  /**
   * Whether the row's second line has to earn its place.
   *
   * On a phone it does: a line of vertical space per row is the difference
   * between five departures on a screen and eight, and a clock time that merely
   * restates the countdown is the cheapest thing on the row to drop. On a wider
   * screen it does not, because the space is there and an always-drawn line
   * keeps every row the same height.
   */
  terseTimes: boolean;
  stop: boolean;
}

/**
 * Whether the screen is too narrow to carry every optional slot.
 *
 * The breakpoint is the same one the stylesheet uses for its narrow layout, in
 * the one place a render can ask about it. A phone does not change width except
 * when it is turned over, which `render` is told about below.
 */
export function narrowViewport(): boolean {
  return typeof window !== 'undefined' && typeof window.matchMedia === 'function'
    ? window.matchMedia('(max-width: 480px)').matches
    : false;
}

function columnsOf(board: Board, routes: BoardRoutes | undefined): Columns {
  const route = routes !== undefined && routes.rows.size > 0;
  return {
    // On a phone a board with both an interchange and a journey has more fixed
    // width than the screen, and both end up at fifty pixels, which is not a
    // width anything is legible at. The journey wins, because it answers the
    // same question with more in it: where to get off, what to catch, and when
    // you arrive, chosen per row rather than configured once. On a wider screen
    // both fit and both are shown, because the configured interchange is a
    // question somebody asked for by name.
    connection: board.connection !== undefined && !(route && narrowViewport()),
    route,
    // With a journey on a phone, keep the stop time in the sheet. Two
    // adjacent arrivals (stop and doorstep) are easy to mistake for each other.
    arrival: board.arriveAt !== undefined && !(route && narrowViewport()),
    terseTimes: narrowViewport(),
    stop: board.stops.length > 1,
  };
}

function gridTemplate(columns: Columns): string {
  // Which of the two wide cells absorbs the space a screen has spare.
  //
  // On a phone there is none to absorb, so the destination takes it and the
  // journey is pinned; the widths in the narrow media query say so. On a wide
  // screen there is a great deal, and giving it to the destination put four
  // hundred pixels of nothing between a departure and the journey it belongs
  // to, which is two glances to read one row. So there the destination is
  // capped at a width a station name fits in and the journey takes the rest,
  // which also buys back the characters of the exit name it was ellipsising.
  // A row with no journey has nothing else to give the space to, so the
  // destination keeps it.
  const destination = columns.route
    ? 'minmax(var(--col-destination-min), var(--col-destination-max))'
    : 'minmax(var(--col-destination-min), 1fr)';
  const parts = ['var(--col-minutes)', 'var(--col-badge)', destination];
  // The journey keeps a floor the destination does not. When the row runs out of
  // room something has to give, and the destination is the cheaper thing to
  // squeeze: it is already abbreviated, the same word is on every row of the
  // group, and the tooltip repeats it. A journey squeezed below its floor stops
  // naming a station at all, which is the whole reason the column exists.
  if (columns.route) parts.push('minmax(var(--col-route-min), var(--col-route))');
  if (columns.connection) parts.push('minmax(0, var(--col-connection))');
  if (columns.arrival) parts.push('minmax(0, var(--col-arrival))');
  // Allowed to reach zero, unlike the alarm column beside it. A grid whose fixed
  // tracks add up to more than the row is wide does not wrap or ellipsise: it
  // runs the last column off the side of the card, where the reader sees nothing
  // at all and the page reports no overflow because the card clips it. The stop
  // tag is the one that can vanish without the row losing its meaning, and it is
  // repeated in the sheet.
  // The alarm keeps a floor and may grow for its bell: a track sized only to
  // its content collapses on the rows that have no reminder, and then the
  // columns stop lining up down the board.
  // No track for the platform and none for the state. They are one badge in the
  // row's corner rather than two cells, so they cost the grid nothing at all;
  // see `stateBadge`.
  parts.push('minmax(var(--col-alarm), max-content)');
  if (columns.stop) parts.push('minmax(0, var(--col-stop))');
  return parts.join(' ');
}

/**
 * A link to the expanded view of one journey.
 *
 * In a browser tab it is exactly what it looks like: an anchor to a second
 * document, opened in a new tab so the board stays where it was, with every
 * affordance a link has (long press to copy, middle click, "open in") working
 * because nothing here reimplemented them.
 *
 * Installed to a home screen there are no tabs. A new-tab link then either does
 * nothing or throws the reader out into the browser, and either way the board
 * is gone. So the href stays, because it is still the address this journey has
 * and still the thing a share carries, and the tap is intercepted to draw the
 * same view over the board instead.
 */
function routeAnchor(handoff: RouteHandoff, className: string, text?: string): HTMLAnchorElement {
  const node = document.createElement('a');
  node.className = className;
  if (text !== undefined) node.textContent = text;
  node.href = routeUrl(handoff);
  if (standalone()) {
    node.addEventListener('click', (event) => {
      event.preventDefault();
      event.stopPropagation();
      openRouteOverlay(handoff);
    });
  } else {
    node.target = '_blank';
    node.rel = 'noopener';
  }
  return node;
}

/**
 * The commute slot: where this departure puts you down, what you catch there,
 * and when you arrive. A tight option is one that only works if the first leg
 * runs early, so it is never the recommendation and says so when asked.
 */
/** How long ago this row's journey was worked out, or zero when it is this run's. */
function carriedAge(dep: Departure, context: BoardContext): number {
  const plannedAt = context.routes?.plannedAt?.get(rowKey(dep));
  return plannedAt === undefined ? 0 : Math.max(0, Date.now() - plannedAt);
}

function renderRoute(dep: Departure, board: Board, context: BoardContext, usual: Map<string, string>): HTMLElement {
  // A cancelled departure gets no route, however good the planner thinks it is.
  // The planner works from the timetable and does not always know the vehicle
  // has been withdrawn, and a recommendation to take a train that is not running
  // is worse than no recommendation.
  if (dep.cancelled) return slot('route');
  const planned = context.routes?.rows.get(rowKey(dep));
  const option = planned?.best ?? planned?.options[0];
  if (option === undefined) {
    // A row whose plan is still being worked on says so rather than looking like
    // a row with no journey. The two are different answers and a reader acts on
    // them differently.
    if (context.planning === null) return slot('route');
    const waiting = el('span', 'route route-planning');
    waiting.append(el('span', 'spinner'));
    waiting.setAttribute('aria-label', 'planning this journey');
    return waiting;
  }
  const options = planned?.options ?? [option];

  const better = usual.get(normaliseLine(dep.line)) !== undefined && usual.get(normaliseLine(dep.line)) !== option.exitStop;
  // Dimmed either because the whole plan came off the disk from a previous
  // visit, or because this row's own journey was carried over from an earlier
  // search and is getting old. The second is not an error: a search answers for
  // the rows it found and a row can drop out of one and come back in the next,
  // so the last journey anybody found is still the best answer available. Past
  // a few minutes it stops being one worth acting on without a second look.
  const stale = context.routesStale || carriedAge(dep, context) > ROUTE_AGEING_MS ? ' route-stale' : '';
  // A link, not a span: the expanded view is a page with its own address, so it
  // opens in a new tab, it can be shared, and the browser's own affordances for
  // "this goes somewhere" all work without being reimplemented.
  const node = routeAnchor(
    handoffFor({
      board: board.title,
      destination: context.destinationName,
      destinationKey: context.destinationKey,
      timezone: context.timezone,
      plannedAt: context.routesAt ?? context.now,
      departure: dep,
      from: board.title,
      options,
    }),
    `route${option.tight ? ' tight' : ''}${better && !option.tight ? ' better' : ''}${stale}`,
  );

  node.append(slotHead(option));
  node.append(timeNode(option.arrival, context.now, context.timezone, 'route-arrival'));

  const notes = { better, origin: context.routes?.origin };
  // On a desktop this is the anchored popover on hover, and a click follows the
  // link. On a phone the row above it opens the sheet, which carries this same
  // journey and the links out of it: one tap target per row, because a row two
  // centimetres tall divided into six of them is six ways to miss.
  attachTip(node, () => routeTip(dep, board, context, options, notes), {
    label: journeySummary(option, context.timezone, context.now),
    tapOpens: false,
  });
  return node;
}

/**
 * The tooltip for a journey slot: the recommendation in full, then the other
 * ways of making the same trip, each of which expands where it stands.
 *
 * Three rather than all of them, because past the third every option is worse
 * on every measure than something already listed, and the tooltip has to stay
 * readable on a phone held in one hand.
 */
const TIP_OPTIONS_SHOWN = 3;

function routeTip(
  dep: Departure,
  board: Board,
  context: BoardContext,
  options: readonly RouteOption[],
  notes: { better: boolean; origin: BoardRoutes['origin'] | undefined },
): HTMLElement {
  const body = el('div', 'tip-body tip-journey');
  const shown = options.slice(0, TIP_OPTIONS_SHOWN);
  const best = shown[0] as RouteOption;

  const head = el('div', 'tip-head');
  head.append(lineBadge(dep));
  head.append(timeNode(dep.realtime, context.now, context.timezone, 'tip-departure'));
  head.append(el('span', 'tip-title', `${board.title} → ${context.destinationName}`));
  body.append(head);

  body.append(renderJourney(best, context.timezone, context.now, notes));

  if (shown.length > 1) {
    body.append(el('h4', 'tip-alternatives-title', 'Alternatives'));
    const list = el('ul', 'tip-alternatives');
    shown.slice(1).forEach((option, offset) => {
      const item = el('li', `tip-alternative${option.tight ? ' tight' : ''}`);
      const toggle = button('tip-alternative-line', alternativeLine(option, context.timezone));
      const detail = el('div', 'tip-alternative-detail');
      detail.hidden = true;
      detail.append(renderJourney(option, context.timezone, context.now, { origin: notes.origin }));
      toggle.addEventListener('click', (event) => {
        event.stopPropagation();
        detail.hidden = !detail.hidden;
      });
      item.append(toggle);
      const open = routeAnchor(
        handoffFor({
          board: board.title,
          destination: context.destinationName,
          destinationKey: context.destinationKey,
          timezone: context.timezone,
          plannedAt: context.routesAt ?? context.now,
          departure: dep,
          from: board.title,
          options: [...options],
          first: offset + 1,
        }),
        'tip-alternative-open',
        'open',
      );
      item.append(open);
      item.append(detail);
      list.append(item);
    });
    body.append(list);
  }

  if (context.routesStale && context.routesAt !== null) {
    const age = Math.max(0, Math.round((Date.now() - context.routesAt) / 1000));
    body.append(el('p', 'tip-note', `from the last visit, ${age} s old; planning again now`));
  } else {
    // Said only when it is true of this row: the board as a whole may have been
    // planned a moment ago and this row's journey carried over from earlier.
    const carried = carriedAge(dep, context);
    if (carried > ROUTE_AGEING_MS) {
      body.append(
        el('p', 'tip-note', `this journey was found ${Math.round(carried / 60_000)} min ago; the last search did not offer one`),
      );
    }
  }

  // The label says where it goes, and where it goes depends on whether there is
  // anywhere to go. "a new tab" is a promise the installed app cannot keep.
  const open = routeAnchor(
    handoffFor({
      board: board.title,
      destination: context.destinationName,
      destinationKey: context.destinationKey,
      timezone: context.timezone,
      plannedAt: context.routesAt ?? context.now,
      departure: dep,
      from: board.title,
      options: [...options],
    }),
    'tip-open',
    standalone() ? 'Open full view' : 'Open in a new tab',
  );
  body.append(open);
  return body;
}

/**
 * What a row's sheet is about, stable across re-renders.
 *
 * The board is rebuilt from scratch several times a minute, so the element a
 * sheet was opened from does not survive its own explanation. The key is how the
 * replacement claims it: same departure, same sheet, re-pointed rather than
 * closed.
 */
function rowTipKey(dep: Departure, context: BoardContext): string {
  // The board is part of it. Two boards on one stop draw the same departure,
  // a whole-stop board with journeys and a one-line board without, and a key
  // that named only the departure let whichever board rendered last claim the
  // open sheet and rebuild it with its own context: the journey vanished from
  // a sheet the reader had just opened. It surfaced the moment a sheet could
  // redraw itself while open, which the onward calls landing now does.
  return `row|${context.profileKey}|${context.index}|${rowKey(dep)}|${dep.direction}`;
}

/**
 * What is known about where a departure goes, shared across the boards that
 * show it: the run is the same run whichever board it is on.
 */
function rowCallsKey(dep: Departure, context: BoardContext): string {
  return `calls|${context.profileKey}|${rowKey(dep)}|${dep.direction}`;
}

/**
 * What the sheet currently says, cheaply.
 *
 * Compared on every render. Equal leaves the open sheet alone, which is the
 * point: a reader halfway down a leg list is not interrupted by a redraw that
 * would have produced the same list. Different rebuilds the body in place,
 * because then the journey really has changed under them.
 */
function rowTipSignature(
  dep: Departure,
  planned: BoardRoutes['rows'] extends Map<string, infer V> ? V | undefined : never,
  planning: boolean,
  calls: string,
): string {
  const head = `${dep.realtime}|${dep.delayMin}|${dep.cancelled}|${platformOf(dep) ?? ''}|${dep.realtimeKnown}|${dep.arrival?.at ?? ''}|${calls}`;
  if (planning && planned === undefined) return `${head}|planning`;
  const options = planned?.options ?? [];
  return `${head}|${options.map((option) => `${option.exitStop}:${option.arrival}:${option.transfers}:${option.tight}`).join(',')}`;
}

/**
 * What the open sheet's call list currently says, cheaply.
 *
 * Peeked rather than asked: this runs for every row on the board on every
 * render, and asking would start a lookup per row, which is the one thing the
 * lazy loading is there to prevent. A row nothing has opened contributes the
 * same constant every time and so never rebuilds anything.
 */
function callsSignature(dep: Departure, context: BoardContext): string {
  const key = rowCallsKey(dep, context);
  const state = peekCalls(key);
  if (state === undefined) return 'none';
  if (state.kind !== 'ready') return state.kind;
  return `${state.calls.length}|${callsExpanded(key) ? 'all' : 'head'}`;
}

/**
 * This run's own record of the call it makes here, when something has already
 * asked where the run goes.
 *
 * Peeked, never asked, for the same reason `callsSignature` peeks: this runs
 * per row per render, and asking would start a lookup for every row on the
 * board. So it is the last source a platform falls back to and it contributes
 * only where a sheet has already been opened; a badge that needed a request to
 * appear would be a request per row for a two-character badge.
 */
function callFor(dep: Departure, context: BoardContext): TripCall | null {
  const state = peekCalls(rowCallsKey(dep, context));
  if (state === undefined || state.kind !== 'ready') return null;
  return state.calls.find((call) => sameStopArea(call.stopId, dep.stop)) ?? null;
}

/**
 * Where this run goes next, in a few words.
 *
 * Only for the rows where it settles something. A rapid-transit line calls
 * everywhere and its next two stops say nothing a rider does not know; a
 * regional service calls at the places worth naming and only at those, so its
 * next two calls are the difference between the train that runs through the
 * centre and the one that turns off before it.
 */
function viaHint(dep: Departure, context: BoardContext, count: number): string | null {
  const state = onwardCalls(rowCallsKey(dep, context), dep);
  if (state.kind !== 'ready') return null;
  const names = state.calls.slice(0, count).map((call) => compact(call.name));
  if (names.length === 0) return null;
  return `via ${names.join(' \u00b7 ')}`;
}

/**
 * Why there are no onward calls, in a sentence a reader can act on.
 *
 * One sentence per cause rather than one for all of them. They are not the same
 * news: a stop the aggregator does not carry is a fault in the plumbing, a run
 * it does not list is a gap in the data, and a request that did not arrive is
 * nothing about the run at all and will be asked again. A reader at a stop with
 * a phone and no console is the only person who can tell which they have, and
 * one sentence for all three hid a real fault for months.
 */
function callsGapNote(gap: CallsGap): string {
  if (gap === 'no-stop-times') return 'The aggregator lists no stop times at this stop.';
  if (gap === 'no-match') return 'No run in the aggregator\u2019s list here matches this departure.';
  if (gap === 'no-sequence') return 'The aggregator publishes no stop sequence for this run.';
  return 'Could not reach the aggregator. This will be tried again.';
}

/**
 * The run's remaining calls, as the sheet's own section.
 *
 * Arrival times rather than a bare list of names: the question behind "does it
 * stop there" is almost always "and when would I be there", and the two
 * together also say how long the ride is, which no other part of the page does.
 */
function callsSection(dep: Departure, context: BoardContext): HTMLElement {
  const key = rowCallsKey(dep, context);
  const state = onwardCalls(key, dep);
  if (state.kind === 'loading') {
    const wait = el('p', 'tip-planning');
    wait.append(el('span', 'spinner'));
    wait.append(el('span', undefined, 'reading where this goes\u2026'));
    return wait;
  }
  if (state.kind === 'unknown') {
    return el('p', 'tip-note', callsGapNote(state.gap));
  }
  if (state.calls.length === 0) {
    return el('p', 'tip-note', 'This is the last stop of the run.');
  }

  const wrap = el('div', 'tip-calls');
  wrap.append(el('h4', 'tip-section', 'Calls at'));
  const whole = callsExpanded(key);
  const shown = whole ? state.calls : state.calls.slice(0, SHEET_CALLS);
  const list = el('ul', 'tip-call-list');
  for (const call of shown) {
    const item = el('li', 'tip-call');
    item.append(el('span', 'tip-call-name', call.name));
    item.append(el('span', 'tip-call-time', clockTime(call.arrivalMs, context.timezone)));
    list.append(item);
  }
  wrap.append(list);
  const rest = state.calls.length - shown.length;
  if (rest > 0) {
    // One way only. The sheet is a glance, and a control that folds a list the
    // reader just unfolded is a second decision about something they have
    // already decided.
    const more = button('tip-more', `and ${rest} more`);
    more.addEventListener('click', () => {
      expandCalls(key);
      context.onChange();
    });
    wrap.append(more);
  }
  return wrap;
}

/**
 * The whole of one departure, as the sheet a tap on its row opens.
 *
 * One sheet rather than one per cell. A row is a line badge, a destination, two
 * times, a journey, a platform and a state mark inside about two centimetres of
 * height, and asking a finger to choose between them is asking it to miss: the
 * destination answered a tap by starting a text selection, and the line badge
 * answered by doing nothing at all. Everything a row knows is in here, in the
 * order it is asked about: what it is and when it goes, then how to ride it to
 * where you are going.
 */
function rowSheet(dep: Departure, board: Board, context: BoardContext, usual: Map<string, string>): HTMLElement {
  const body = el('div', 'tip-body tip-sheet-body');

  const head = el('div', 'tip-head');
  head.append(lineBadge(dep));
  head.append(el('span', 'tip-title', dep.destination));
  body.append(head);

  const rows = el('dl', 'tip-rows');
  const row = (term: string, value: Node | string): void => {
    rows.append(el('dt', undefined, term));
    const dd = el('dd');
    if (typeof value === 'string') dd.textContent = value;
    else dd.append(value);
    rows.append(dd);
  };
  row('planned', timeNode(dep.planned, context.now, context.timezone));
  row('expected', timeNode(dep.realtime, context.now, context.timezone));
  row('delay', dep.delayMin === 0 ? 'on time' : `${dep.delayMin > 0 ? '+' : ''}${dep.delayMin} min`);
  const platform = platformOf(dep);
  if (platform !== null) row('platform', platform);
  row('stop', dep.stopTag ?? stopTagOf(dep.stop, board.stopLabels));
  if (board.arriveAt !== undefined && dep.arrival !== undefined) {
    const at = arriveLabel(board.arriveAt);
    row(
      `at ${at}`,
      dep.arrival === null
        ? 'not found'
        : `${timeLabel(dep.arrival.at, context.now, context.timezone)}, ${arrivalKind(dep.arrival)}`,
    );
  }
  row('times from', dep.realtimeKnown && !context.planned ? `${dep.backend}, live` : `${dep.backend}, timetable`);
  const exact = roundedAway(dep, context.now);
  if (exact !== null) row('in', exact);
  body.append(rows);

  if (dep.viaUnverified === true) {
    // This board keeps only the departures whose vehicle still calls at a place,
    // and this one could not be checked against it. Saying so is the honest
    // report: hiding what cannot be verified teaches a reader to distrust the
    // board, and keeping it silently teaches them to distrust the filter.
    body.append(
      el(
        'p',
        'tip-note',
        'Direction unverified: this run could not be checked against the route this board asks for, so it is shown on its direction letter alone.',
      ),
    );
  }
  if (dep.cancelled) body.append(el('p', 'tip-warning', 'This departure is cancelled.'));
  if (dep.sev) body.append(el('p', 'tip-note', 'A replacement service, not the usual vehicle.'));

  const planned = context.routes?.rows.get(rowKey(dep));
  const options = planned?.options ?? [];
  if (options.length > 0) {
    const best = planned?.best ?? options[0];
    const better =
      best !== undefined && usual.get(normaliseLine(dep.line)) !== undefined && usual.get(normaliseLine(dep.line)) !== best.exitStop;
    body.append(el('h4', 'tip-section', `To ${context.destinationName}`));
    body.append(routeTip(dep, board, context, options, { better, origin: context.routes?.origin }));
  } else if (context.planning !== null) {
    // The sheet opens before the plan exists rather than refusing to open. It
    // fills itself in when the plan lands, because the sheet is bound to the
    // departure and not to the element it was opened from.
    const wait = el('p', 'tip-planning');
    wait.append(el('span', 'spinner'));
    wait.append(el('span', undefined, `planning the journey to ${context.destinationName}\u2026`));
    body.append(wait);
  } else if (!dep.cancelled && context.routes !== undefined) {
    const note = el('p', 'tip-note', `No journey to ${context.destinationName} from this departure.`);
    // Why, not just that. The two reasons a slot is empty are "this train is not
    // the way to go", which is ordinary, and "the planner offered one and it was
    // refused", which is a bug. They look the same on the board, and the only
    // place a reader can be told them apart is here, because the phone they are
    // holding at the stop has no console.
    const miss = planned?.miss;
    if (miss !== undefined) note.append(el('span', 'tip-miss', ` No journey: ${miss}.`));
    body.append(note);
  }

  // Last, and deliberately. The reader opened this to choose a train, and the
  // journey is that choice; where the train calls afterwards is what confirms
  // it. Put above the journey, as it first was, a call list long enough to be
  // useful pushed the journey past the bottom of a sheet that is capped at a
  // fraction of the screen, so the answer was there and off-screen, which reads
  // exactly like it having been taken away.
  body.append(callsSection(dep, context));

  return body;
}

/**
 * The platform, and whether the time is live, as one mark in the row's corner.
 *
 * Two facts that were two slots and are now one badge, because they were
 * competing for the same scarce thing. The platform was a column two characters
 * wide that cost the destination a quarter of its width; the live mark was a
 * column too, and it overflowed on the reader's phone in every form it took,
 * because a grid track is a promise about width that cannot be kept in a font
 * this machine does not have.
 *
 * So neither is a track. The badge is positioned in the corner, out of the flow,
 * where it costs the row nothing at all, and the colour it is painted carries
 * the state the word used to: green when the operator is reporting this trip,
 * grey when the time comes off the timetable, red and struck when the departure
 * is cancelled. A row with no platform gets the same badge with nothing in it,
 * so the colour still reads and the corner still looks like one thing rather
 * than like something missing. The words for all of it are in the sheet.
 */
function stateBadge(dep: Departure, context: BoardContext): HTMLElement {
  const known = dep.realtimeKnown && !context.planned;
  const state = dep.cancelled ? 'state-cancelled' : known ? 'state-live' : 'state-plan';
  // Whatever feed knows it; see `platformOf`. The corner used to sit empty for
  // a whole category of service at some stations because the primary feed
  // publishes no track for it, while another feed had it all along.
  const platform = platformOf(dep, callFor(dep, context));
  const node = el('span', `platform ${state}${platform === null ? ' platform-empty' : ''}`);
  if (platform !== null) node.textContent = platform;
  const where = platform === null ? '' : `platform ${platform}, `;
  // Not `title`: the row this badge sits in already carries the page's own
  // tooltip (the sheet), and a native bubble on top of it would say the same
  // thing twice.
  node.setAttribute(
    'aria-label',
    dep.cancelled
      ? `${where}cancelled`
      : known
        ? `${where}a live time reported by the operator`
        : context.planned
          ? `${where}a timetable for the moment you picked, not a live time`
          : dep.realtime - context.now <= REPORTING_HORIZON_MS
            ? `${where}the operator has not started reporting this trip yet`
            : `${where}timetable: too far ahead for the operator to be reporting it yet`,
  );
  return node;
}

/** What kind of figure an arrival is, in the words the sheet and the label use. */
function arrivalKind(arrival: NonNullable<Departure['arrival']>): string {
  if (arrival.realtimeKnown) return 'live';
  if (arrival.estimated === true) return 'estimated from its delay so far';
  return 'timetable';
}

/**
 * When this row's vehicle reaches the board's far stop.
 *
 * A dash rather than an empty slot when the run was not found there, unlike the
 * onward connection: on a board that asks this, the arrival is the column the
 * rows are ordered by, and a blank in it would read as a layout gap rather than
 * as "this one does not say". Drawn softer when it is only the timetable's, and
 * between the two when it is the timetable moved by a live delay.
 */
function arrivalCell(dep: Departure, board: Board, context: BoardContext): HTMLElement {
  const label = board.arriveAt === undefined ? '' : arriveLabel(board.arriveAt);
  if (dep.arrival === undefined || dep.arrival === null) {
    const node = el('span', 'arrival arrival-unknown', '-');
    node.setAttribute('aria-label', `arrival at ${label} not found`);
    return node;
  }
  const kind = dep.arrival.realtimeKnown ? '' : dep.arrival.estimated === true ? ' arrival-estimate' : ' arrival-plan';
  const node = el('span', `arrival${kind}`);
  node.append(timeNode(dep.arrival.at, context.now, context.timezone, 'arrival-time'));
  node.setAttribute(
    'aria-label',
    `arrives ${label} ${timeLabel(dep.arrival.at, context.now, context.timezone)}, ${arrivalKind(dep.arrival)}`,
  );
  return node;
}

function renderRow(dep: Departure, board: Board, columns: Columns, context: BoardContext, usual: Map<string, string>): HTMLElement {
  const reachable = catchableOnBoard(dep, board, context.now);
  const row = el('li', `row${reachable ? '' : ' unreachable'}${dep.cancelled ? ' row-cancelled' : ''}`);
  // The identity the plan cache uses for this row, on the row itself.
  //
  // A board is redrawn from scratch whenever its departures change, so the
  // element is not the row: two elements a minute apart showing the same
  // departure are different objects with the same meaning. Anything asking
  // "did this row keep its journey across a refresh" has to be able to say
  // which row it means, and every other candidate moves: the countdown ticks,
  // the delay changes, the position shifts as earlier rows leave.
  row.dataset.key = rowKey(dep);
  row.style.gridTemplateColumns = gridTemplate(columns);

  const minutes = el('span', 'minutes');
  fitCountdown(minutes, countdownLabel(dep.realtime, context.now));
  // Registered rather than re-rendered: the tick patches this one text node, so
  // a selection elsewhere in the board survives and nothing else reflows. It
  // goes through `fitCountdown` for the same reason the first draw does: a
  // countdown that crosses the hour changes length as well as value, and a
  // class set once at render would be the wrong class a minute later.
  if (!context.planned) context.ticks.push(() => {
    fitCountdown(minutes, countdownLabel(dep.realtime, Date.now()));
  });
  row.append(minutes);
  row.append(lineBadge(dep));

  const main = el('span', 'row-main');
  const destination = el('span', 'destination', dep.destination);
  // Not `title`: the whole row already carries the page's own tooltip (the
  // sheet), which says the same destination again the moment it opens.
  destination.setAttribute('aria-label', dep.destination);
  main.append(destination);
  const meta = el('span', 'row-times');
  // A clock time that is exactly the countdown plus now says nothing the
  // countdown has not already said, and on a phone it costs a whole second line
  // to say it. So the second line is earned rather than assumed: a delay earns
  // it, because "17:04 (16:58)" is a promise and a fact and the countdown is
  // only the fact; a platform earns it; a replacement service or a cancellation
  // earns it. An on-time departure with none of those is one line, and its
  // clock time is on the sheet with everything else. On a wider screen the line
  // is free, so it is always drawn there and the rows stay aligned.
  const notable = dep.delayMin !== 0 || dep.cancelled || dep.sev;
  // In a future window a countdown alone makes it hard to find a clock time.
  if (!columns.terseTimes || notable || context.planned || minutesUntil(dep.realtime, context.now) >= 60) meta.append(timeGroup(dep, context));
  if (dep.sev) meta.append(el('span', 'flag sev', 'SEV'));
  if (dep.cancelled) meta.append(el('span', 'flag cancelled-flag', 'cancelled'));
  // On the row and not only in the sheet. This board keeps only the departures
  // whose vehicle still calls at a place, and this one could not be checked
  // against it, so it is here on its direction letter alone. A reader glancing
  // down the board is deciding which train to walk to, and a mark that only
  // appears once they have tapped a row is a mark for a decision they have
  // already made. What it means is in the sheet, one tap away.
  if (dep.viaUnverified === true) {
    const flag = el('span', 'flag unverified-flag', '?');
    flag.setAttribute('aria-label', 'direction not verified');
    meta.append(flag);
  }
  if (meta.childNodes.length > 0) main.append(meta);

  // Regional services only; see `viaHint`. On a line of its own, under the
  // times rather than beside them: sharing a line, it was the thing that lost
  // when a delay needed the space, and what was left of it read "vi\u2026",
  // which is a line of a row spent saying nothing. Not beside the destination
  // either, because that column is the one that runs out of room first and a
  // hint is not worth truncating the name the reader is looking for.
  if (dep.mode === 'BAHN') {
    const hint = viaHint(dep, context, HINT_CALLS);
    if (hint !== null) main.append(el('span', 'row-via', hint));
  }
  row.append(main);

  if (columns.route) row.append(renderRoute(dep, board, context, usual));

  if (columns.connection) {
    if (dep.connection === undefined || dep.connection === null) {
      row.append(slot('connection'));
    } else {
      const onward = el('span', 'connection', `${dep.connection.line} ${clockTime(dep.connection.departure, context.timezone)}`);
      const board2 = board.connection;
      // Not `title`: this sits inside the row's own tap target, which already
      // opens the page's own tooltip.
      onward.setAttribute(
        'aria-label',
        board2 === undefined
          ? 'onward departure'
          : `change after ${board2.rideMinutes} min on board and a ${board2.transferMinutes} min transfer`,
      );
      row.append(onward);
    }
  }

  if (columns.arrival) row.append(arrivalCell(dep, board, context));

  row.append(alarmMarker(dep) ?? slot('alarm'));

  if (columns.stop) {
    const tag = dep.stopTag ?? stopTagOf(dep.stop, board.stopLabels);
    const node = el('span', 'stop-tag', tag);
    node.setAttribute('aria-label', `from ${tag}`);
    row.append(node);
  }

  // Last, and out of the flow: it is placed by the stylesheet in the row's
  // corner rather than by the grid, so where it sits among the children is only
  // a question of what a screen reader says last.
  row.append(stateBadge(dep, context));

  attachLongPress(row, () => openAlarmPopup(dep, board, row));
  // The whole row is the tap target, and only on touch: on a desktop a tip that
  // followed the pointer down two hundred rows would be a cursor trail, and the
  // cells there have their own hover explanations anyway.
  attachTip(row, () => rowSheet(dep, board, context, usual), {
    key: rowTipKey(dep, context),
    signature: rowTipSignature(dep, context.routes?.rows.get(rowKey(dep)), context.planning !== null, callsSignature(dep, context)),
    hoverOpens: false,
  });
  return row;
}

/** How far ahead a departure still counts as one the operator ought to be reporting. */
const REPORTING_HORIZON_MS = 60 * 60_000;

interface Strip {
  head: Departure;
  entries: Departure[];
}

function stripGroups(rows: Departure[]): Strip[] {
  const groups = new Map<string, Strip>();
  for (const row of rows) {
    // Per stop as well as per line and direction: two stops with different
    // walking times merged into one rhythm row would describe a service nobody
    // can take from one doorstep.
    const key = JSON.stringify([normaliseLine(row.line), row.direction, row.stop]);
    const group = groups.get(key);
    if (group === undefined) groups.set(key, { head: row, entries: [row] });
    else group.entries.push(row);
  }
  return [...groups.values()].sort((a, b) => (a.entries[0]?.realtime ?? 0) - (b.entries[0]?.realtime ?? 0));
}

/**
 * What a strip row is called.
 *
 * Grouping is by direction letter, because a letter is the only stable key, but
 * a letter means nothing to a reader. So the group is grouped by the code and
 * labelled by its destinations, most frequent first, with the code kept in the
 * tooltip for the day someone needs to check the configuration against the
 * screen.
 */
function stripLabel(group: Strip): { title: string; shown: string[]; truncated: boolean } {
  const counts = new Map<string, number>();
  for (const entry of group.entries) counts.set(entry.destination, (counts.get(entry.destination) ?? 0) + 1);
  const ordered = [...counts.entries()].sort((a, b) => b[1] - a[1] || a[0].localeCompare(b[0])).map(([name]) => name);
  const shown = ordered.slice(0, STRIP_DESTINATIONS);
  const code = group.head.direction === null ? 'no direction code' : `direction ${group.head.direction}`;
  return { title: `${code}. Destinations: ${ordered.join(', ')}`, shown, truncated: ordered.length > shown.length };
}

function renderStrip(rows: Departure[], board: Board, context: BoardContext, usual: Map<string, string>): HTMLElement {
  const list = el('ul', 'strips');
  const multiStop = board.stops.length > 1;
  // Computed over the whole board rather than per group, so a destination that
  // two lines both serve gets one badge and one colour everywhere on the board.
  const badges = destinationBadges(rows.map((row) => row.destination));
  for (const group of stripGroups(rows)) {
    const item = el('li', 'strip');
    const main = el('span', 'strip-main');
    main.append(lineBadge(group.head));

    // A run that terminates short of the others is a different journey, and a
    // strip that hides that sends people onto a train that stops before their
    // stop. When the whole group agrees, the header already says where it goes
    // and nothing is repeated; when it does not, the header itself carries a
    // badge in front of each destination it names, the same badge every one of
    // its times carries, so a reader matches one to the other without a second
    // line to read first.
    const destinations = [...new Set(group.entries.map((entry) => entry.destination))];
    const branching = destinations.length > 1;

    const label = stripLabel(group);
    const direction = el('span', 'direction');
    // The one native tooltip this page keeps: the direction code it names has
    // no other home, and nothing else here duplicates it.
    direction.title = label.title;
    direction.append('→ ');
    label.shown.forEach((name, index) => {
      if (index > 0) direction.append(' / ');
      if (branching) {
        const badge = badges.get(name);
        if (badge !== undefined) direction.append(destinationChip(badge, name));
      }
      direction.append(name);
    });
    if (label.truncated) direction.append(' …');
    main.append(direction);

    // A platform is a property of the group, not of each time in it. A group is
    // one line in one direction from one stop and almost always leaves from one
    // platform, so the group says which one, once, in the same corner badge a
    // row uses, and only the times that differ from it are marked. Almost
    // always: a diversion or a single late run can move one departure, and that
    // one departure is exactly what a reader standing on the usual platform
    // needs told. A group nothing publishes a platform for gets no badge at all.
    const usualPlatform = groupPlatform(group.entries, (entry) => callFor(entry, context));
    if (usualPlatform !== null) {
      const node = el('span', 'platform strip-platform', usualPlatform);
      node.setAttribute('aria-label', `platform ${usualPlatform} (all times unless marked)`);
      main.append(node);
    }
    if (multiStop) {
      const tag = group.head.stopTag ?? stopTagOf(group.head.stop, board.stopLabels);
      const node = el('span', 'stop-tag', tag);
      node.setAttribute('aria-label', `from ${tag}`);
      main.append(node);
    }

    const times = el('span', 'times-strip');
    for (const dep of group.entries) {
      const late = dep.delayMin > 0;
      const early = dep.delayMin < 0;
      const cell = el('span', `time${dep.cancelled ? ' cancelled' : ''}${late ? ' late' : ''}${early ? ' early' : ''}`);
      cell.append(timeNode(dep.realtime, context.now, context.timezone, 'time-clock'));
      if (branching) {
        const badge = badges.get(dep.destination);
        if (badge !== undefined) cell.append(destinationChip(badge, dep.destination));
      }
      // Only the exceptions. A badge on every time repeating what the group's
      // own badge already says is noise that hides the one time it matters.
      const platform = platformOf(dep, callFor(dep, context));
      if (platform !== null && platform !== usualPlatform) {
        const note = el('span', 'time-note', `pl ${platform}`);
        note.setAttribute('aria-label', `platform ${platform}, not this group's usual one`);
        cell.append(note);
      }
      if (dep.cancelled) {
        const struck = el('span', 'time-note');
        struck.append(icon('close'));
        cell.append(struck);
      }
      // The same sheet a row opens, from the same departure. In the strip a time
      // is the only thing there is to tap, so it is the tap target; the group
      // header is a heading and opens nothing.
      attachTip(cell, () => rowSheet(dep, board, context, usual), {
        label: departureLabel(dep, context.timezone, context.now),
        key: rowTipKey(dep, context),
        signature: rowTipSignature(dep, context.routes?.rows.get(rowKey(dep)), context.planning !== null, callsSignature(dep, context)),
      });
      times.append(cell);
    }
    main.append(times);
    item.append(main);
    list.append(item);
  }
  return list;
}

/** One destination badge: procedural colour, full name reachable by a screen reader. */
function destinationChip(badge: DestinationBadge, name: string): HTMLElement {
  const node = el('span', 'dest-badge', badge.text);
  // Only the hue is set here. Saturation, lightness and the text colour belong
  // to the stylesheet, which is the only place that knows about the colour
  // scheme, and the line's own colour is never reused: the line badge beside it
  // already carries that, and two things in one colour saying different things
  // is worse than no colour at all.
  node.style.setProperty('--dest-hue', String(badge.hue));
  // Not `title`: this sits either in the strip's header, which already carries
  // its own tooltip with the direction code, or on a time that already opens
  // the page's own tooltip. A native bubble in either place would duplicate
  // something already on screen or already offered.
  node.setAttribute('aria-label', name);
  return node;
}

/**
 * The open filter popover, kept rather than rebuilt.
 *
 * It is the one piece of this page made of controls the reader operates in
 * place: two number fields they type into and a checkbox per line. A board
 * redraws whenever its departures change, which is every thirty seconds, and
 * redrawing the popover with it threw away a half-typed number, the caret and
 * the focus ring. So the popover is built once per open session and patched
 * from then on, and it is rebuilt only when what it lists has actually changed:
 * a new line appeared at a stop, or the board gained or lost its journeys.
 * Which lines are hidden is not part of that, because the box the reader just
 * clicked is exactly the one a rebuild would take away from them.
 */
interface FilterView {
  id: string;
  shape: string;
  node: HTMLElement;
  sync: (board: Board, context: BoardContext, rows: Departure[]) => void;
}
let filterView: FilterView | null = null;

/** The lines each of a board's stops is currently serving. */
function linesByStop(board: Board): Map<string, Set<string>> {
  const byStop = new Map<string, Set<string>>();
  for (const row of board.departures) {
    const set = byStop.get(row.stop) ?? new Set<string>();
    set.add(normaliseLine(row.line));
    byStop.set(row.stop, set);
  }
  return byStop;
}

/** What the popover is made of, as against what it currently says. */
function filterShape(board: Board, context: BoardContext): string {
  const parts: string[] = [];
  for (const [stop, lines] of linesByStop(board)) {
    parts.push(`@${stopTagOf(stop, board.stopLabels)}`);
    for (const line of [...lines].sort()) parts.push(`${stop}/${line}`);
  }
  parts.push(context.routes === undefined ? 'plain' : 'planned');
  parts.push(board.backend);
  return parts.join(';');
}

function buildFilter(board: Board, context: BoardContext): FilterView {
  const id = boardId(context.profileKey, board.title);
  // The context a handler reads, kept current by `sync`. Closing over the one
  // the popover was built with would leave every control calling back into a
  // render that has since been replaced.
  let live = context;

  // What there is to filter comes from the data, not the configuration: a board
  // that names no lines still serves several, and those are the ones a reader
  // wants to switch off.
  const byStop = linesByStop(board);
  const labels = new Map<string, string>();
  for (const row of board.departures) labels.set(normaliseLine(row.line), row.line);

  const popover = el('div', 'filter-popover');
  const boxes: Array<{ box: HTMLInputElement; key: string }> = [];
  const total = [...byStop.values()].reduce((sum, set) => sum + set.size, 0);
  const emptyNote = el('p', 'filter-empty');

  if (total <= 1) {
    popover.append(el('p', 'filter-empty', 'only one line here, nothing to filter'));
  } else {
    const showStops = byStop.size > 1;
    for (const [stop, lines] of byStop) {
      if (showStops) popover.append(el('p', 'filter-stop', stopTagOf(stop, board.stopLabels)));
      for (const line of [...lines].sort()) {
        const label = document.createElement('label');
        label.className = 'filter-line';
        const box = document.createElement('input');
        box.type = 'checkbox';
        const key = filterKey(stop, line);
        box.checked = !readHidden(id).has(key);
        box.addEventListener('change', () => {
          const next = readHidden(id);
          if (box.checked) next.delete(key);
          else next.add(key);
          writeHidden(id, next);
          live.onChange();
        });
        label.append(box);
        label.append(el('span', undefined, labels.get(line) ?? line));
        popover.append(label);
        boxes.push({ box, key });
      }
    }
  }

  const buffer = context.routes === undefined ? null : appendEarlyBuffer(popover, () => live);
  // Which build this is, somewhere a reader can find it without a console. An
  // installed app can be several deploys behind while the server is current, so
  // "which version am I looking at" has to be answerable from the screen.
  // Which feed answered this board. It is in the bar as well on a wide screen,
  // but not on a phone, where the bar has no room for anything that is not a
  // control, so this is the one place the provenance is always available.
  popover.append(el('p', 'filter-source', `answered by ${board.backend}`));
  const buildLine = el('p', 'filter-build', buildLabel());
  popover.append(buildLine);

  const sync = (current: Board, next: BoardContext, rows: Departure[]): void => {
    live = next;
    for (const entry of boxes) entry.box.checked = !readHidden(id).has(entry.key);
    const hiding = total > 1 && rows.length === 0 && current.departures.length > 0;
    if (hiding) {
      emptyNote.textContent = 'everything is hidden';
      if (emptyNote.parentNode === null) popover.insertBefore(emptyNote, buffer?.first ?? buildLine);
    } else {
      emptyNote.remove();
    }
    if (buffer !== null) buffer.sync(next);
    // The timing lines are text about the last run rather than controls, so
    // they are the one part of the popover that is rewritten on every render.
    for (const stale of [...popover.querySelectorAll('.filter-timing')]) stale.remove();
    appendTiming(popover);
  };

  return { id, shape: filterShape(board, context), node: popover, sync };
}

function renderFilter(board: Board, context: BoardContext, rows: Departure[]): HTMLElement {
  const id = boardId(context.profileKey, board.title);
  const shape = filterShape(board, context);
  if (filterView === null || filterView.id !== id || filterView.shape !== shape) {
    filterView = buildFilter(board, context);
  }
  filterView.sync(board, context, rows);
  return filterView.node;
}

/**
 * How long the last refresh took, on this device.
 *
 * Here rather than in a console because the device the question is about is a
 * phone, and a phone has no console. The numbers measured on a laptop answer a
 * different question than the one a reader is asking when they say it feels
 * slow.
 */
function appendTiming(popover: HTMLElement): void {
  const run = lastRun();
  if (run === null) return;
  popover.append(el('p', 'filter-timing', describe(run)));
  for (const line of describeBoards(run)) popover.append(el('p', 'filter-timing filter-timing-board', line));
}

/**
 * The tight-connection window, on planned boards only.
 *
 * It belongs in the filter rather than the bar because it changes what one
 * board shows and means nothing on the others, and because widening it is an
 * occasional question ("what if I run for it") rather than a setting.
 */
function appendEarlyBuffer(
  popover: HTMLElement,
  live: () => BoardContext,
): { first: HTMLElement; sync: (context: BoardContext) => void } {
  const label = document.createElement('label');
  label.className = 'filter-buffer';
  label.append(el('span', undefined, 'tight window'));
  const input = document.createElement('input');
  input.type = 'number';
  input.min = '0';
  input.max = '15';
  input.step = '1';
  input.value = String(live().earlyBufferMinutes);
  input.title = 'how many minutes early an onward departure may be and still be offered as tight';
  input.addEventListener('change', () => {
    const value = Number(input.value);
    if (!Number.isFinite(value) || value < 0) return;
    live().onEarlyBuffer(Math.min(15, Math.round(value)));
  });
  label.append(input);
  label.append(el('span', 'filter-buffer-unit', 'min'));
  popover.append(label);

  // What a walked minute is worth. It sits next to the tight window because the
  // two are the same kind of question, "how do I actually want to travel", and
  // like it, it is not saved: it is asked about one board on one evening.
  const weight = document.createElement('label');
  weight.className = 'filter-buffer';
  weight.append(el('span', undefined, 'walking costs'));
  const factor = document.createElement('input');
  factor.type = 'number';
  factor.min = '1';
  factor.max = '5';
  factor.step = '0.5';
  factor.value = String(live().walkWeight);
  factor.title = 'what one minute on foot is worth in minutes on a vehicle. 1 ranks by arrival alone.';
  factor.addEventListener('change', () => {
    const value = Number(factor.value);
    if (!Number.isFinite(value) || value < 1) return;
    live().onWalkWeight(Math.min(5, value));
  });
  weight.append(factor);
  weight.append(el('span', 'filter-buffer-unit', '\u00d7'));
  popover.append(weight);

  return {
    first: label,
    // A field the reader is typing in is theirs until they leave it. Writing the
    // model's value into a focused number input is how a half-typed "12" becomes
    // a "1" again.
    sync: (context: BoardContext): void => {
      const active = document.activeElement;
      if (active !== input) {
        const value = String(context.earlyBufferMinutes);
        if (input.value !== value) input.value = value;
      }
      if (active !== factor) {
        const value = String(context.walkWeight);
        if (factor.value !== value) factor.value = value;
      }
    },
  };
}

/** Which board's filter popover is open, if any. Null when none is. */
let openFilter: string | null = null;

/**
 * Boards that have had departures in them at some point this session.
 *
 * Skeleton rows are a promise that something is coming, and they are the right
 * answer exactly once: the first time a board is drawn with nothing in it. After
 * that the board has real rows, and replacing them with grey bars during every
 * refresh is taking information away to show that work is happening, which the
 * progress line already says without moving anything.
 */
const seenContent = new Set<string>();

export function closeFilters(): void {
  openFilter = null;
  filterView = null;
}

export function renderBoard(board: Board, context: BoardContext): HTMLElement {
  const id = boardId(context.profileKey, board.title);
  const columns = columnsOf(board, context.routes);
  const view = viewOf(context.profileKey, board, context.routes !== undefined);
  const rows = visibleRows(context.profileKey, board);

  const section = el('section', `board board-${view}`);
  section.id = `board-${context.index}`;

  const header = el('header', 'board-header');
  const cycle = button('board-title', board.title);
  cycle.setAttribute('aria-label', `${board.title}: showing ${view}; click for ${nextView(view)}`);
  cycle.setAttribute('aria-expanded', String(view !== 'collapsed'));
  cycle.addEventListener('click', () => {
    writeView(id, nextView(view));
    context.onChange();
  });
  header.append(cycle);

  const marks = el('span', 'board-marks');
  if (board.backend !== context.barBackend) {
    const node = el('span', 'backend', board.backend);
    node.setAttribute('aria-label', `answered by ${board.backend}, which is not the source the rest of the page used`);
    marks.append(node);
  }
  const hidden = readHidden(id);
  if (hidden.size > 0) marks.append(el('span', 'filter-mark', `${hidden.size} hidden`));
  const filterButton = button('filter-button');
  filterButton.append(icon('gear'));
  filterButton.setAttribute('aria-label', 'filter the lines on this board');
  filterButton.addEventListener('click', (event) => {
    event.stopPropagation();
    openFilter = openFilter === id ? null : id;
    context.onChange();
  });
  marks.append(filterButton);

  // Where this board goes and how far away it starts, on the header's own line
  // rather than on two lines under it.
  //
  // Both are standing facts about the board: they do not change between
  // refreshes and nobody re-reads them. Two full-width lines each was three
  // lines of chrome before the first departure, repeated once per board, which
  // on a phone is most of a departure per board given away to text the reader
  // learned the first time. Beside the title they are still there to be read
  // and cost nothing, because the title never fills its line.
  //
  // A board that fixes its own destination has to say so: a screen of boards
  // all called "platform 11 to 14" would otherwise be four boards with no
  // visible difference and four different answers.
  const note = el('span', 'board-note');
  if (context.destinationFixed === true && context.destinationName !== '') {
    note.append(el('span', 'board-destination', `to ${context.destinationName}`));
  }
  // The same for a board whose right-hand times are somewhere else's: without
  // it a column of clock times beside the departures is a column of what.
  if (columns.arrival && board.arriveAt !== undefined) {
    note.append(el('span', 'board-destination', `arrival at ${arriveLabel(board.arriveAt)}`));
  }
  const collapsed = view === 'collapsed';
  if (collapsed) {
    // A collapsed board has nothing else to say, so the slot that would carry
    // the walk carries why there is nothing under the title instead.
    const next = rows.find((dep) => dep.realtime >= context.now);
    note.append(
      el('span', 'board-walk', next === undefined ? 'collapsed, nothing in the window' : `collapsed, next in ${minutesUntil(next.realtime, context.now)} min`),
    );
  } else {
    note.append(el('span', 'board-walk', describeWalk(board.stops, board, (stop) => stopTagOf(stop, board.stopLabels))));
  }
  header.append(note);
  header.append(marks);
  section.append(header);
  if (collapsed) return section;

  if (openFilter === id) section.append(renderFilter(board, context, rows));

  if (context.status.kind === 'error') {
    const box = el('p', 'board-error');
    box.append(el('span', undefined, `could not load: ${context.status.detail}`));
    const retry = button('retry', 'retry');
    retry.addEventListener('click', context.onRetry);
    box.append(retry);
    section.append(box);
    return section;
  }

  if (board.departures.length > 0) seenContent.add(id);

  if (context.status.kind === 'loading' && !seenContent.has(id)) {
    const note = context.status.backend === null ? 'loading' : `${context.status.backend} · page ${context.status.page}`;
    section.append(el('p', 'board-progress', note));
    const skeleton = el('ul', 'rows skeleton');
    for (let index = 0; index < 4; index += 1) skeleton.append(el('li', 'row row-skeleton'));
    section.append(skeleton);
    return section;
  }

  if (rows.length === 0) {
    if (board.departures.length > 0) {
      // A filter fact, not a fetch fact: true while a fetch is in flight and
      // true afterwards, and the reader is the one who made it true.
      section.append(el('p', 'empty', 'every line here is hidden'));
      return section;
    }
    // "Nothing in the window" is a claim about a completed answer. Saying it
    // while the answer is still on its way is how a board that is merely slow
    // comes to look like a board that is over for the night.
    if (context.status.kind === 'loading') {
      const note = context.status.backend === null ? 'refreshing' : `${context.status.backend} · page ${context.status.page}`;
      section.append(el('p', 'board-progress', note));
      return section;
    }
    section.append(el('p', 'empty', 'nothing in the window'));
    return section;
  }

  if (context.status.kind === 'loading') {
    const note = context.status.backend === null ? 'refreshing' : `${context.status.backend} · page ${context.status.page}`;
    section.append(el('p', 'board-progress', note));
  }

  // The journeys arrive after the departures and take longer, so a board says
  // so rather than leaving its journey slots empty and unexplained.
  if (context.planning !== null) {
    section.append(
      el('p', 'board-progress board-planning', `planning · Transitous · ${context.planning.position}/${context.planning.total}`),
    );
  } else if (context.routes !== undefined && context.routesStale && context.routesAt !== null) {
    const age = Math.max(0, Math.round((Date.now() - context.routesAt) / 1000));
    const note = el('p', 'board-progress board-stale', `journeys from the last visit, ${age}s old`);
    note.setAttribute(
      'aria-label',
      `journeys from the last visit, ${age}s old: these arrival times were planned before this page was opened, and are being planned again now`,
    );
    section.append(note);
  }

  if (view === 'integrated') {
    section.append(renderStrip(rows, board, context, usualExits(context.routes?.rows ?? new Map())));
    return section;
  }

  const usual = context.routes === undefined ? new Map<string, string>() : usualExits(context.routes.rows);
  // A board with a far stop is always in arrival order: that order is the answer
  // it exists to give, and the one tram's rows side by side are how it gives it.
  const ordered = columns.arrival
    ? byArrival(rows)
    : context.sortByArrival && columns.route
      ? [...rows].sort((a, b) => arrivalOf(a, context.routes?.rows) - arrivalOf(b, context.routes?.rows) || a.realtime - b.realtime)
      : rows;
  const list = el('ul', 'rows');
  let highlighted = false;
  for (const dep of ordered) {
    const node = renderRow(dep, board, columns, context, usual);
    if (!highlighted && catchableOnBoard(dep, board, context.now)) {
      node.classList.add('first-catchable');
      highlighted = true;
    }
    list.append(node);
  }
  section.append(list);
  return section;
}

/** The walking time this board would use for a row, for the alarm popup's seed. */
export function walkFor(board: Board, dep: Departure): number {
  return walkMinutesFor(board, dep.stop);
}
