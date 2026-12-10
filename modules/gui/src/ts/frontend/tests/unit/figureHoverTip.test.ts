//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { expect, it } from 'vitest';
import {
  createHoverTipTracker,
  hoverTipFromResult,
  layoutHoverTip,
  type HoverTip,
} from '../../src/panels/figureHoverTip';
//=============================================================================
const tip: HoverTip = {
  point: [0.5, 0.5],
  rows: [
    { label: 'X', value: '5' },
    { label: 'Y', value: '50' },
  ],
  fontName: 'Helvetica',
  fontSize: 10,
};
// Every character as wide as half the font, as a fixed measure.
const measure = (text: string, _font: string, pixels: number) => text.length * 0.5 * pixels;
//=============================================================================
it('reads the tip of a hover answer, a lone row included', () => {
  expect(hoverTipFromResult({ hover: { found: false } })).toBeNull();
  expect(hoverTipFromResult(null)).toBeNull();
  const lone = hoverTipFromResult({
    hover: {
      found: true,
      point: [0.25, 0.75],
      rows: { label: 'X', value: '1' },
      fontName: 'Arial',
      fontSize: 12,
      axesHandle: 7,
    },
  });
  expect(lone).toEqual({
    point: [0.25, 0.75],
    rows: [{ label: 'X', value: '1' }],
    fontName: 'Arial',
    fontSize: 12,
    axesHandle: 7,
  });
  expect(hoverTipFromResult({ hover: { found: true, point: [0, 0], rows: [] } })).toBeNull();
});
//=============================================================================
it('places the box north-east of the point, as a pinned tip', () => {
  const layout = layoutHoverTip(tip, { width: 400, height: 300 }, [0, 0, 1, 1], measure);
  const fontPixels = (10 * 96) / 72;
  expect(layout.x).toBe(200.5);
  expect(layout.y).toBe(150.5);
  expect(layout.east).toBe(true);
  expect(layout.left).toBe(201.5);
  expect(layout.height).toBeCloseTo(13 + 2 * 1.25 * fontPixels, 10);
  expect(layout.top).toBeCloseTo(150.5 - 1 - layout.height, 10);
  // the value starts 0.55 font size past its label
  expect(layout.labelWidths[0]).toBeCloseTo(0.5 * fontPixels + 0.55 * fontPixels, 10);
});
//=============================================================================
it('turns the box toward the inside of the axes near their top-right corner', () => {
  const corner: HoverTip = { ...tip, point: [0.88, 0.12] };
  const layout = layoutHoverTip(corner, { width: 400, height: 300 }, [0.1, 0.1, 0.8, 0.8], measure);
  expect(layout.east).toBe(false);
  expect(layout.left + layout.width).toBeCloseTo(layout.x - 1, 10);
  expect(layout.top).toBeCloseTo(layout.y + 1, 10);
});
//=============================================================================
it('asks one point at a time, the latest winning, and drops answers once cleared', async () => {
  const asked: [number, number][] = [];
  const answers: ((tip: HoverTip | null) => void)[] = [];
  const shown: (HoverTip | null)[] = [];
  const tracker = createHoverTipTracker(
    (x, y) => {
      asked.push([x, y]);
      return new Promise((resolve) => answers.push(resolve));
    },
    (value) => shown.push(value)
  );
  tracker.move(1, 1);
  tracker.move(2, 2);
  tracker.move(3, 3);
  expect(asked).toEqual([[1, 1]]);
  answers[0](tip);
  await new Promise((resolve) => setTimeout(resolve, 0));
  expect(shown).toEqual([tip]);
  expect(asked).toEqual([
    [1, 1],
    [3, 3],
  ]);
  tracker.clear();
  answers[1](tip);
  await new Promise((resolve) => setTimeout(resolve, 0));
  expect(shown).toEqual([tip, null]);
});
//=============================================================================
