import { idbGet, idbSet, STORE_BOARDS } from './idb.ts';
import type { ExportedConfig } from './types.ts';
import type { Departure, Mode } from '../model.ts';
import type { Window } from '../backends/types.ts';
import { normaliseLine } from '../filter.ts';

// The importer keeps stop times as seconds relative to the service day's
// local noon minus 12 hours. The starts are epoch seconds, so neither the
// phone's timezone nor a clock change alters the service calendar.
type Call = [calendar: number, run: string, line: string, mode: Mode, direction: 'H' | 'R',
  destination: string, point: string, platform: string | null, departure: number, arrival: number, pickup: boolean];

export interface MvgSchedule {
  version: 1;
  from: number;
  until: number;
  starts: number[][];
  stops: Record<string, Call[]>;
}

export function parseSchedule(data: unknown): MvgSchedule {
  const s = data as MvgSchedule;
  if (s?.version !== 1 || !(s.from < s.until) || !Array.isArray(s.starts) || !s.stops ||
      !s.starts.every((days) => Array.isArray(days) && days.every(Number.isFinite)) ||
      !Object.values(s.stops).every((rows) => Array.isArray(rows) && rows.every((r) =>
        Array.isArray(r) && r.length === 11 && s.starts[r[0]] && Number.isFinite(r[8]) && Number.isFinite(r[9])))) {
    throw new Error('Invalid MVG schedule');
  }
  return s;
}

// A plain package checkout has no published schedule. A missing or unreadable
// asset leaves the two network sources available.
export async function readSchedule(url: string): Promise<MvgSchedule | undefined> {
  try {
    const response = await fetch(url, { signal: AbortSignal.timeout(5000) });
    if (!response.ok) return;
    const bytes = new Uint8Array(await response.arrayBuffer());
    const body = bytes[0] === 0x1f && bytes[1] === 0x8b
      ? new Response(new Blob([bytes]).stream().pipeThrough(new DecompressionStream('gzip')))
      : new Response(bytes);
    return parseSchedule(await body.json());
  } catch {
    return;
  }
}

// Undefined means the feed cannot answer. An empty array means the calendar
// has no service here, which matters on holidays and after the last trip.
export function scheduledRows(
  schedule: MvgSchedule | undefined, stop: string, window: Window,
  lines?: readonly string[], modes?: readonly Mode[], arrivals = false,
): Departure[] | undefined {
  const calls = schedule?.stops[stop];
  if (!schedule || !calls || window.fromMs < schedule.from * 1000 || window.toMs >= schedule.until * 1000) return;
  const wanted = new Set(lines?.map(normaliseLine));
  const covered = new Set<string>();
  const active = new Map<number, number[]>();
  const rows: Departure[] = [];
  for (const [service, run, line, mode, direction, destination, stopPoint, platform, dep, arr, pickup] of calls) {
    if (modes && !modes.includes(mode)) continue;
    const label = normaliseLine(line);
    if (wanted.size && !wanted.has(label)) continue;
    covered.add(label);
    if (!pickup && !arrivals) continue;
    let days = active.get(service);
    if (!days) {
      days = schedule.starts[service]!.filter((d) => d * 1000 <= window.toMs && (d + 172800) * 1000 >= window.fromMs);
      active.set(service, days);
    }
    for (const day of days) {
      const planned = (day + (arrivals ? arr : dep)) * 1000;
      if (planned < window.fromMs || planned > window.toMs) continue;
      rows.push({ stop, line, mode, direction, destination, stopPoint, platform,
        planned, realtime: planned, delayMin: 0, realtimeKnown: false, cancelled: false, sev: false,
        backend: 'MVG GTFS', runId: `gtfs:${day}:${run}` });
    }
  }
  if ([...wanted].some((line) => !covered.has(line))) return;
  return rows.sort((a, b) => a.planned - b.planned);
}

// Keep the server's weekly updates for later offline visits. The snapshot
// URL changes with the published subset, so an old install cannot donate its
// cached timetable to a different set of boards.
interface SavedSchedule {
  url: string;
  checked: number;
  schedule: MvgSchedule;
}

export async function browserSchedule(url: string): Promise<MvgSchedule | undefined> {
  const saved = await idbGet<SavedSchedule>(STORE_BOARDS, 'mvg-schedule');
  if (saved?.url === url && saved.schedule.until * 1000 > Date.now()) {
    try {
      return parseSchedule(saved.schedule);
    } catch { /* fall through to the packaged timetable */ }
  }
  return readSchedule(url);
}

export async function syncSchedule(url: string, config: ExportedConfig): Promise<void> {
  const saved = await idbGet<SavedSchedule>(STORE_BOARDS, 'mvg-schedule');
  if (saved?.url === url && Date.now() - saved.checked < 86400_000 && config.schedule) return;
  const schedule = await readSchedule('api/schedule');
  if (!schedule || Date.now() < schedule.from * 1000 || Date.now() >= schedule.until * 1000) return;
  config.schedule = schedule;
  await idbSet(STORE_BOARDS, 'mvg-schedule', { url, checked: Date.now(), schedule });
}
