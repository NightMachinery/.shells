import { expect, test } from 'bun:test';
import { scheduledRows, parseSchedule, type MvgSchedule } from '../src/page/schedule.ts';
import { stopDepartures } from '../src/page/data.ts';
import { attachArrivals } from '../src/arrive.ts';
import { createMvgBackend } from '../src/backends/mvg.ts';
import { createTransitousBackend } from '../src/backends/transitous.ts';
import { mockFetch, failingFetch } from './helpers.ts';

const schedule: MvgSchedule = {
  version: 1, from: 0, until: 259200, starts: [[0, 172800]],
  stops: {
    origin: [
      [0, 'run', 'X', 'BUS', 'R', 'End', 'point', '2', 86490, 86460, true],
      [0, 'next', 'X', 'BUS', 'R', 'End', 'point', '2', 87690, 87660, true],
    ],
    end: [[0, 'run', 'X', 'BUS', 'R', 'End', 'exit', null, 87400, 87300, false]],
  },
};
const window = { fromMs: 86400000, toMs: 88000000 };
const board = { title: 'X', lines: ['X'], walkMinutes: 0, stops: ['origin'] };

test('service calendars include the previous night, with distinct arrival and pickup times', () => {
  const local = parseSchedule(schedule);
  const rows = scheduledRows(local, 'origin', window)!;
  expect(rows.map((r) => r.planned)).toEqual([86490000, 87690000]);
  expect(scheduledRows(local, 'end', window)).toEqual([]);
  const farTimetable = scheduledRows(local, 'end', window, undefined, undefined, true)!;
  attachArrivals(rows, { far: [], farTimetable }, board);
  expect(rows[0]?.arrival?.at).toBe(87300000);
  expect(rows[1]?.arrival).toBeNull();
  expect(rows[0]?.tripId).toBeUndefined();
  expect(scheduledRows(local, 'origin', { fromMs: 100000000, toMs: 101000000 })).toEqual([]);
  expect(scheduledRows(local, 'origin', { fromMs: 270000000, toMs: 271000000 })).toBeUndefined();
  expect(scheduledRows(local, 'origin', window, ['missing'])).toBeUndefined();
  expect(() => parseSchedule({version: 1})).toThrow();
});

test('MVG overrides a half-minute GTFS departure even when delayed or cancelled', async () => {
  const primary = mockFetch(() => [{
    label: 'X', lineId: 'test:a:b:R', transportType: 'BUS', cancelled: true,
    plannedDepartureTime: 86460000, realtimeDepartureTime: 86580000, realtime: true,
  }]);
  const live = createMvgBackend({ fetchImpl: primary.fetchImpl, now: () => window.fromMs });
  const secondary = failingFetch();
  const timetable = createTransitousBackend({ fetchImpl: secondary.fetchImpl });
  const rows = await stopDepartures({ schedule, live, timetable, outcomes: new Map() }, 'origin', window, board);
  expect(rows.map((r) => [r.backend, r.cancelled])).toEqual([['mvg', true], ['MVG GTFS', false]]);
  expect(secondary.urls).toEqual([]);
});

test('an offline board can read the local calendar without either upstream', async () => {
  const failed = failingFetch();
  const live = createMvgBackend({ fetchImpl: failed.fetchImpl });
  const timetable = createTransitousBackend({ fetchImpl: failed.fetchImpl });
  const rows = await stopDepartures({ schedule, live, timetable, outcomes: new Map() }, 'origin', window, board);
  expect(rows.length).toBe(2);
  expect(rows.every((r) => r.backend === 'MVG GTFS' && !r.realtimeKnown)).toBe(true);
});
