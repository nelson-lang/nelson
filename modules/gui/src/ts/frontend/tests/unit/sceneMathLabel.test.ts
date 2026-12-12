//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it } from 'vitest';
import { drawMathLayout } from '../../src/replayer/sceneReplayer';
import type { UIMathLayout } from '../../src/rpc/types';
//=============================================================================
// A context that records what is drawn.
function recordingContext() {
  const calls: string[] = [];
  const ctx = {
    font: '',
    textAlign: 'left',
    textBaseline: 'alphabetic',
    fillStyle: '#000000',
    fillText: (t: string, x: number, y: number) =>
      calls.push(`text ${t} ${x} ${y} ${ctx.font} ${ctx.textAlign} ${ctx.fillStyle}`),
    beginPath: () => calls.push('begin'),
    moveTo: (x: number, y: number) => calls.push(`move ${x} ${y}`),
    lineTo: (x: number, y: number) => calls.push(`line ${x} ${y}`),
    closePath: () => calls.push('close'),
    fill: () => calls.push('fill'),
  };
  return { ctx: ctx as unknown as CanvasRenderingContext2D, calls };
}
//=============================================================================
const fraction: UIMathLayout = {
  width: 16,
  ascent: 14,
  descent: 6,
  runs: [
    { t: 'π', x: 8, y: 5, size: 12, family: 'serif', bold: false, italic: true, centered: true },
    { t: '2', x: 8, y: -6, size: 12, family: 'serif', bold: false, italic: false, centered: true },
  ],
  rules: [[0, 1, 16, 1, 16, 2, 0, 2]],
};
//=============================================================================
describe('drawMathLayout', () => {
  it('centres the block on the origin, middled on its height', () => {
    const { ctx, calls } = recordingContext();
    drawMathLayout(ctx, fraction, 'center', 'middle');
    // left -8, baseline (14 - 6) / 2 = 4
    expect(calls[0]).toBe('text π 0 -1 italic 12px serif center #000000');
    expect(calls[1]).toBe('text 2 0 10 12px serif center #000000');
    expect(calls.slice(2)).toEqual([
      'begin',
      'move -8 3',
      'line 8 3',
      'line 8 2',
      'line -8 2',
      'close',
      'fill',
    ]);
  });
  it('aligns the block right and on its top', () => {
    const { ctx, calls } = recordingContext();
    drawMathLayout(ctx, fraction, 'right', 'top');
    expect(calls[0]).toBe('text π -8 9 italic 12px serif center #000000');
  });
  it('draws a run with its own color, then goes back to the text color', () => {
    const { ctx, calls } = recordingContext();
    const colored: UIMathLayout = {
      ...fraction,
      runs: [{ ...fraction.runs[0], color: '#ff0000' }, fraction.runs[1]],
    };
    drawMathLayout(ctx, colored, 'center', 'middle');
    expect(calls[0]).toBe('text π 0 -1 italic 12px serif center #ff0000');
    expect(calls[1]).toBe('text 2 0 10 12px serif center #000000');
    expect((ctx as unknown as { fillStyle: string }).fillStyle).toBe('#000000');
  });
});
//=============================================================================
