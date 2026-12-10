//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { beforeEach, expect, it } from 'vitest';
import {
  STALE_INPUT_MS,
  figureInputLatency,
  noteFigureFramePresented,
  noteFigureInput,
  resetFigureInputLatency,
} from '../../src/panels/figureInputLatency';
//=============================================================================
beforeEach(() => resetFigureInputLatency());
//=============================================================================
it('measures from the oldest input waiting to the next frame of its figure', () => {
  noteFigureInput(1, 100);
  noteFigureInput(1, 120);
  noteFigureInput(2, 110);
  noteFigureFramePresented(1, 150);
  // a second frame with no input after it measures nothing
  noteFigureFramePresented(1, 170);
  noteFigureFramePresented(2, 140);
  const stats = figureInputLatency();
  expect(stats.count).toBe(2);
  expect(stats.samples).toEqual([50, 30]);
  expect(stats.max).toBe(50);
  expect(stats.last).toBe(30);
  expect(window.__nelsonFigureInputLatency?.count).toBe(2);
});
//=============================================================================
it('drops an input no frame answered', () => {
  noteFigureInput(1, 0);
  // a later input replaces it once stale
  noteFigureInput(1, STALE_INPUT_MS + 10);
  noteFigureFramePresented(1, STALE_INPUT_MS + 40);
  expect(figureInputLatency().samples).toEqual([30]);
  noteFigureInput(1, 0);
  noteFigureFramePresented(1, STALE_INPUT_MS + 1);
  expect(figureInputLatency().count).toBe(1);
});
//=============================================================================
