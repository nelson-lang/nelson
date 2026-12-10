//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The time from an input sent to the engine (a press, a motion, a release over a figure)
// to the first frame of that figure shown after it. The oldest input not yet answered
// is the one measured: the motions coalesced after it wait as long.
//=============================================================================
export interface FigureInputLatency {
  count: number;
  last: number;
  max: number;
  // the latest samples, in milliseconds
  samples: number[];
}
//=============================================================================
declare global {
  interface Window {
    __nelsonFigureInputLatency?: FigureInputLatency;
    __nelsonResetFigureInputLatency?: () => void;
  }
}
//=============================================================================
const KEPT_SAMPLES = 128;
// an input with no frame after it (a press nothing listens to) is dropped after this time
export const STALE_INPUT_MS = 2000;
const pending = new Map<number, number>();
let stats: FigureInputLatency = emptyStats();
//=============================================================================
function emptyStats(): FigureInputLatency {
  return { count: 0, last: 0, max: 0, samples: [] };
}
//=============================================================================
function publish(): void {
  if (typeof window === 'undefined') return;
  window.__nelsonFigureInputLatency = stats;
  window.__nelsonResetFigureInputLatency = resetFigureInputLatency;
}
//=============================================================================
export function resetFigureInputLatency(): void {
  pending.clear();
  stats = emptyStats();
  publish();
}
//=============================================================================
export function figureInputLatency(): FigureInputLatency {
  return { ...stats, samples: [...stats.samples] };
}
//=============================================================================
export function noteFigureInput(handle: number, at: number = performance.now()): void {
  const waiting = pending.get(handle);
  if (waiting === undefined || at - waiting > STALE_INPUT_MS) pending.set(handle, at);
}
//=============================================================================
export function noteFigureFramePresented(handle: number, at: number = performance.now()): void {
  const since = pending.get(handle);
  if (since === undefined) return;
  pending.delete(handle);
  const latency = at - since;
  if (!(latency >= 0) || latency > STALE_INPUT_MS) return;
  stats = {
    count: stats.count + 1,
    last: latency,
    max: Math.max(stats.max, latency),
    samples: [...stats.samples.slice(-(KEPT_SAMPLES - 1)), latency],
  };
  publish();
}
//=============================================================================
