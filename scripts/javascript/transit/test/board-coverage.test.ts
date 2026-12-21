import { expect, test } from 'bun:test';
import { createMvgBackend } from '../src/backends/mvg.ts';
import { createTransitousBackend } from '../src/backends/transitous.ts';
import { stopDepartures } from '../src/page/data.ts';
import { FIXTURE_NOW, mockFetch } from './helpers.ts';

const at = (minute: number) => FIXTURE_NOW + minute * 60_000;
const board = { title: 'Test', stops: ['test'], walkMinutes: 0 };

function sources(fail = false) {
  // A page whose last timestamp is well past the horizon, but with a hole
  // between the next few departures and the overnight service.
  const primary = mockFetch(() => [16, 36, 490].map((minute) => ({
    label: 'X1', transportType: 'TRAM', lineId: 'test:1:0:R', destination: 'End',
    plannedDepartureTime: at(minute), realtimeDepartureTime: at(minute === 16 ? 20 : minute),
    cancelled: minute === 36, realtime: true,
  })));
  const secondary = mockFetch(() => {
    if (fail) throw new Error('offline');
    return { stopTimes: [16, 36, 56, 76, 96, 116, 136, 156, 176, 196].map((minute) => ({
      mode: 'TRAM', routeShortName: 'X1', directionId: 1, headsign: 'End U',
      place: { scheduledDeparture: new Date(at(minute)).toISOString() },
    })) };
  });
  const live = createMvgBackend({ fetchImpl: primary.fetchImpl, now: () => FIXTURE_NOW });
  const timetable = createTransitousBackend({ fetchImpl: secondary.fetchImpl });
  return { live, timetable, outcomes: new Map(), urls: secondary.urls };
}

for (const minutes of [180, 240]) {
  test(`fills a sparse live response across a ${minutes}-minute board without reviving cancelled runs`, async () => {
    const backends = sources();
    const rows = await stopDepartures(backends, 'test', { fromMs: at(0), toMs: at(minutes) }, board);
    expect(rows.map((row) => row.realtime)).toEqual([20, 36, 56, 76, 96, 116, 136, 156, 176, 196].filter((m) => m <= minutes).map(at));
    expect(rows[0]?.backend).toBe('mvg');
    expect(rows[1]?.cancelled).toBe(true);
    expect(rows[2]?.backend).toBe('transitous');
    expect(rows[2]?.realtimeKnown).toBe(false);
    expect(new URL(backends.urls[0]!).searchParams.get('time')).toBe(new Date(at(0)).toISOString());
  });
}

test('keeps the live rows when the timetable is unavailable', async () => {
  const rows = await stopDepartures(sources(true), 'offline', { fromMs: at(0), toMs: at(180) }, board);
  expect(rows.map((row) => row.realtime)).toEqual([at(20), at(36)]);
});
