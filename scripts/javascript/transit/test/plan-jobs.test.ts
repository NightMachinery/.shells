import { describe, expect, test } from 'bun:test';
import { directRoutes, planJobs, planProfile, rowKey } from '../src/page/commute.ts';
import type { Board, Departure } from '../src/model.ts';
import type { ExportedBoard, ExportedConfig, ExportedProfile } from '../src/page/types.ts';

// Which boards a planning run searches for. The case under test is the page
// behind a planning server patching the server's answer: it plans the boards
// the server could not answer for, and must not plan the ones it could, which
// would be the phone doing the server's whole job a second time.

const STOP = 'de:00000:1';
const PLACE_STOP = 'de:00000:9';

function exported(title: string, commute: boolean): ExportedBoard {
  return {
    title,
    stops: [STOP],
    modes: null,
    lines: null,
    direction: null,
    via: null,
    destinations: null,
    walk_minutes: 5,
    walk_minutes_by_stop: null,
    stop_labels: null,
    commute,
    connection: null,
  };
}

const PROFILE: ExportedProfile = {
  key: 'home',
  title: 'Home',
  boards: [exported('a', true), exported('b', false), exported('c', true), exported('d', true)],
};

const CONFIG: ExportedConfig = {
  schema_version: 1,
  defaults: {
    horizon_minutes: 60,
    backend: 'transitous',
    fallback: null,
    transport_types: ['BUS'],
    timezone: 'Europe/Berlin',
    home: null,
  },
  backends: { mvg_base_url: 'https://example.invalid/mvg', transitous_base_url: 'https://example.invalid/transitous' },
  profiles: [PROFILE],
  places: [{ name: 'there', label: 'There', lat: null, lon: null, stop: PLACE_STOP }],
};

function board(title: string): Board {
  return { title, stops: [STOP], backend: 'transitous', departures: [], walkMinutes: 5 };
}

const BOARDS = PROFILE.boards.map((entry) => board(entry.title));

describe('planJobs', () => {
  test('plans every commute board when not told otherwise', () => {
    const jobs = planJobs({ config: CONFIG, profile: PROFILE, boards: BOARDS, destinationKey: 'there' });
    expect(jobs.map((job) => job.index)).toEqual([0, 2, 3]);
  });

  test('told which boards, plans only those, and never a board that is not a commute board', () => {
    const jobs = planJobs({
      config: CONFIG,
      profile: PROFILE,
      boards: BOARDS,
      destinationKey: 'there',
      onlyIndexes: new Set([1, 3]),
    });
    expect(jobs.map((job) => job.index)).toEqual([3]);
  });
});

describe('direct commute from a matched arrival', () => {
  const start = Date.UTC(2026, 0, 1, 17, 30);
  const dep: Departure = {
    line: '9', mode: 'BUS', destination: 'Terminus', stop: STOP,
    planned: start, realtime: start, delayMin: 0, cancelled: false, sev: false,
    platform: null, direction: 'R', backend: 'mvg', realtimeKnown: false,
    arrival: { at: start + 15 * 60_000, realtimeKnown: false },
  };
  const ride: Board = { ...board('bus'), departures: [dep], arriveAt: { stop: PLACE_STOP, label: 'Park' } };
  const job = {
    board: ride, index: 0, stop: STOP, destinationKey: 'there',
    targets: [{ name: 'There', place: { id: PLACE_STOP }, walkMinutes: 5 }],
  };

  test('adds the configured final walk to the same vehicle’s arrival', () => {
    const row = directRoutes(job)?.rows.get(rowKey(dep));
    expect(row?.best?.arrival).toBe(start + 20 * 60_000);
    expect(row?.best?.legs.map((leg) => leg.kind)).toEqual(['transit', 'walk']);
    expect(row?.best?.exitStopName).toBe('Park');
  });

  test('does not infer rides for other targets, transfers, missing times or cancellations', () => {
    expect(directRoutes({ ...job, targets: [] })).toBeNull();
    expect(directRoutes({ ...job, board: { ...ride, connection: {
      stop: STOP, lines: ['2'], rideMinutes: 5, transferMinutes: 3,
    } } })).toBeNull();
    for (const change of [{ arrival: null }, { cancelled: true }, { arrival: { at: start, realtimeKnown: false } }]) {
      expect(directRoutes({ ...job, board: { ...ride, departures: [{ ...dep, ...change }] } })).toBeNull();
    }
  });

  test('a direct journey to the stop needs no external planner or walk', async () => {
    const routes = await planProfile({
      config: CONFIG, profileKey: PROFILE.key, profile: PROFILE, boards: [ride],
      destinationKey: 'there', startMs: start,
    });
    const row = routes?.boards.get(0)?.rows.get(rowKey(dep));
    expect(row?.best?.legs.length).toBe(1);
    expect(row?.best?.arrival).toBe(dep.arrival?.at);
  });
});
