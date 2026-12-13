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
import {
  canvasPlaceOf,
  canvasShift,
  createDrawingAreaReporter,
  drawingAreaInPlace,
  drawingAreaOrigin,
  reportAfterOwnResize,
  windowKeptSize,
  type DrawingAreaMessage,
  type DrawingAreaReport,
} from '../../src/panels/figureWindowPlace';
//=============================================================================
// A canvas `height` pixels high whose top edge sits `top` pixels down the page.
function canvasAt(top: number, height: number, left = 0): Element {
  return {
    getBoundingClientRect: () => ({ left, top, bottom: top + height }),
  } as Element;
}
//=============================================================================
describe('canvasShift', () => {
  it('does not move a window that is not placed yet', () => {
    expect(canvasShift(null, { left: 0, bottom: 351 })).toEqual({ shiftX: 0, shiftY: 0 });
  });
  it('moves the window down by the height of a bar that went above the canvas', () => {
    // the menu bar, 26.4 pixels high, goes: the canvas comes up in the page and the
    // window, not resized yet, lends it that height
    const before = canvasPlaceOf(canvasAt(71.2, 280), 280);
    const now = canvasPlaceOf(canvasAt(44.8, 306.4), 280);
    const shift = canvasShift(before, now);
    expect(shift.shiftX).toBe(0);
    expect(shift.shiftY).toBeCloseTo(26.4, 9);
  });
  it('moves the window up by the height of a bar that appeared above the canvas', () => {
    const before = canvasPlaceOf(canvasAt(0, 280), 280);
    const now = canvasPlaceOf(canvasAt(45, 235), 280);
    expect(canvasShift(before, now)).toEqual({ shiftX: 0, shiftY: -45 });
  });
  it('leaves the window in place when a bar appears under the canvas', () => {
    // the canvas lost 28 pixels at its bottom: the window grows downward to give them back
    const before = canvasPlaceOf(canvasAt(45, 280), 280);
    const now = canvasPlaceOf(canvasAt(45, 252), 280);
    expect(canvasShift(before, now)).toEqual({ shiftX: 0, shiftY: 0 });
  });
  it('follows a panel that opens left of the canvas', () => {
    const before = canvasPlaceOf(canvasAt(45, 280), 280);
    const now = canvasPlaceOf(canvasAt(45, 280, 280), 280);
    expect(canvasShift(before, now)).toEqual({ shiftX: -280, shiftY: 0 });
  });
  it('moves the window down by the height a script takes off the figure', () => {
    // Position [220 130 420 280] becomes [220 130 380 260]: the bottom edge stays
    const before = canvasPlaceOf(canvasAt(41, 280), 280);
    const now = canvasPlaceOf(canvasAt(41, 280), 260);
    expect(canvasShift(before, now)).toEqual({ shiftX: 0, shiftY: 20 });
  });
  it('moves the window up by the height a script adds to the figure', () => {
    const before = canvasPlaceOf(canvasAt(41, 260), 260);
    const now = canvasPlaceOf(canvasAt(41, 260), 340);
    expect(canvasShift(before, now)).toEqual({ shiftX: 0, shiftY: -80 });
  });
  it('does not move the window again when the same size is asked twice', () => {
    // the place kept after a request is the one the canvas is about to take
    const asked = canvasPlaceOf(canvasAt(41, 280), 260);
    expect(canvasShift(asked, canvasPlaceOf(canvasAt(41, 280), 260))).toEqual({
      shiftX: 0,
      shiftY: 0,
    });
  });
  it('follows a toolbar that wraps on a second row while the figure narrows', () => {
    // asked for 260 pixels of height under a 41 pixel toolbar, which then takes 82
    const asked = canvasPlaceOf(canvasAt(41, 280), 260);
    const now = canvasPlaceOf(canvasAt(82, 219), 260);
    expect(canvasShift(asked, now)).toEqual({ shiftX: 0, shiftY: -41 });
  });
});
//=============================================================================
describe('canvasPlaceOf', () => {
  it('reads the bottom left corner of the canvas in the page', () => {
    expect(canvasPlaceOf(canvasAt(71.2, 280, 3))).toEqual({ left: 3, bottom: 351.2 });
  });
  it('gives the corner the canvas will have at another height', () => {
    expect(canvasPlaceOf(canvasAt(71, 280, 3), 260)).toEqual({ left: 3, bottom: 331 });
  });
});
//=============================================================================
describe('drawingAreaOrigin', () => {
  const view = { screenX: 420, screenY: 167, innerHeight: 367, screenHeight: 864 };
  it('takes the client area of the window when there is no canvas', () => {
    expect(drawingAreaOrigin(view, null)).toEqual({ x: 420, y: 330 });
  });
  it('measures from the bottom edge of the canvas, not of the window', () => {
    // a details bar 28 pixels high sits under the canvas
    expect(drawingAreaOrigin(view, { left: 0, bottom: 339 })).toEqual({ x: 420, y: 358 });
  });
  it('gives the same origin whatever bars sit above the canvas', () => {
    const withBars = drawingAreaOrigin(view, { left: 0, bottom: 367.2 });
    // without the bars the window is 67 pixels shorter and starts 67 pixels lower
    const withoutBars = drawingAreaOrigin(
      { ...view, screenY: 234, innerHeight: 300 },
      { left: 0, bottom: 300.2 }
    );
    expect(withBars).toEqual({ x: 420, y: 330 });
    expect(withoutBars).toEqual(withBars);
  });
  it('adds what sits left of the canvas and never goes under the screen', () => {
    expect(drawingAreaOrigin({ ...view, screenY: 700 }, { left: 12, bottom: 367 })).toEqual({
      x: 432,
      y: 0,
    });
  });
});
//=============================================================================
describe('drawingAreaInPlace', () => {
  const told = { x: 420, y: 330, width: 420, height: 300 };
  it('is false before the host was told any place', () => {
    expect(drawingAreaInPlace(null, told)).toBe(false);
  });
  it('takes the pixel rounding of the display scale as the same place', () => {
    expect(drawingAreaInPlace(told, { ...told, x: 419, y: 332 })).toBe(true);
  });
  it('sees a drawing area that a bar pushed down the screen', () => {
    // a menu bar went and the window lost its height at the bottom
    expect(drawingAreaInPlace(told, { ...told, y: 351 })).toBe(false);
  });
  it('sees a drawing area that moved sideways', () => {
    expect(drawingAreaInPlace(told, { ...told, x: 423 })).toBe(false);
  });
});
//=============================================================================
describe('windowKeptSize', () => {
  it('is false for a window that never took the size of the figure', () => {
    expect(windowKeptSize(null, { w: 420, h: 321 })).toBe(false);
  });
  it('takes a pixel of rounding as the same size', () => {
    expect(windowKeptSize({ w: 420, h: 321 }, { w: 420, h: 321 })).toBe(true);
    expect(windowKeptSize({ w: 420, h: 321 }, { w: 421, h: 320 })).toBe(true);
  });
  it('sees a window the user resized', () => {
    expect(windowKeptSize({ w: 420, h: 321 }, { w: 420, h: 323 })).toBe(false);
    expect(windowKeptSize({ w: 420, h: 321 }, { w: 500, h: 321 })).toBe(false);
  });
});
//=============================================================================
describe('reportAfterOwnResize', () => {
  const told = { x: 219, y: 129, width: 420, height: 280 };
  it('tells the place of a window that just opened', () => {
    expect(reportAfterOwnResize(null, told)).toBe('place');
  });
  it('tells nothing when a bar came or went around a drawing area left as it was', () => {
    expect(reportAfterOwnResize(told, { ...told, x: 220, y: 128 })).toBe('none');
  });
  it('tells the new size of a drawing area a script resized in place', () => {
    // the bottom left corner stayed, give or take the rounding of the display scale
    expect(reportAfterOwnResize(told, { x: 220, y: 130, width: 380, height: 260 })).toBe('size');
  });
  it('tells a new width alone, and a new height alone', () => {
    expect(reportAfterOwnResize(told, { ...told, width: 421 })).toBe('size');
    expect(reportAfterOwnResize(told, { ...told, height: 279 })).toBe('size');
  });
  it('tells the place of a drawing area that ended elsewhere', () => {
    // the window kept its top edge: the bottom edge came up by the 20 pixels taken off
    expect(reportAfterOwnResize(told, { x: 219, y: 149, width: 380, height: 260 })).toBe('place');
    expect(reportAfterOwnResize(told, { ...told, x: 179 })).toBe('place');
  });
});
//=============================================================================
describe('createDrawingAreaReporter', () => {
  // A window whose page is giving it the size of its first frame, 420 by 280.
  function openingWindow() {
    const state = {
      area: { x: 455, y: 340, width: 300, height: 180 } as DrawingAreaReport,
      frame: { width: 420, height: 280 },
      barsMoving: false,
    };
    const windowSized = { current: false };
    const ownResize = { current: true };
    const sent: DrawingAreaMessage[] = [];
    const tick = createDrawingAreaReporter({
      measure: () => state.area,
      frameSize: () => state.frame,
      windowSized,
      ownResize,
      barsMoving: () => state.barsMoving,
      send: (message) => sent.push(message),
    });
    return { state, windowSized, ownResize, sent, tick };
  }
  // The same window once it is open at [219 129 420 280] and the host knows it.
  function openWindow() {
    const page = openingWindow();
    page.state.area = { x: 219, y: 129, width: 420, height: 280 };
    page.windowSized.current = true;
    page.tick(true);
    page.sent.length = 0;
    return page;
  }
  // The page takes a frame of another size and drives its window to it.
  function resizeTo(page: ReturnType<typeof openingWindow>, area: DrawingAreaReport) {
    page.state.frame = { width: area.width, height: area.height };
    page.ownResize.current = true;
    page.windowSized.current = false;
    // the resize event sees each step of the window, the last one included
    page.state.area = area;
    page.tick();
    page.windowSized.current = true;
  }
  it('tells nothing while the window takes the size of the figure', () => {
    const page = openingWindow();
    page.tick();
    page.tick(true);
    expect(page.sent).toEqual([]);
  });
  it('tells the place of a window that just opened, once it is painted', () => {
    const page = openingWindow();
    page.state.area = { x: 219, y: 129, width: 420, height: 280 };
    page.windowSized.current = true;
    page.tick();
    expect(page.sent).toEqual([]);
    page.tick(true);
    expect(page.sent).toEqual([
      {
        x: 219,
        y: 129,
        width: 420,
        height: 280,
        baseWidth: 420,
        baseHeight: 280,
        originKept: false,
      },
    ]);
    expect(page.ownResize.current).toBe(false);
  });
  it('tells nothing more while nothing changes', () => {
    const page = openWindow();
    page.tick();
    page.tick(true);
    expect(page.sent).toEqual([]);
  });
  it('tells the size a script gave the figure, although the resize event saw it first', () => {
    const page = openWindow();
    resizeTo(page, { x: 220, y: 128, width: 380, height: 260 });
    page.tick(true);
    expect(page.sent).toEqual([
      {
        x: 220,
        y: 128,
        width: 380,
        height: 260,
        baseWidth: 380,
        baseHeight: 260,
        originKept: true,
      },
    ]);
  });
  it('leaves a resize it drove to the call made once it is painted', () => {
    const page = openWindow();
    resizeTo(page, { x: 219, y: 129, width: 380, height: 260 });
    page.tick();
    expect(page.sent).toEqual([]);
    page.tick(true);
    expect(page.sent).toHaveLength(1);
    // told once: the poll that follows has nothing to add
    page.tick();
    expect(page.sent).toHaveLength(1);
  });
  it('tells nothing when a bar came or went around the drawing area', () => {
    const page = openWindow();
    resizeTo(page, { x: 219, y: 130, width: 420, height: 280 });
    page.tick(true);
    expect(page.sent).toEqual([]);
    expect(page.ownResize.current).toBe(false);
  });
  it('tells where the drawing area ended when the resize moved it', () => {
    const page = openWindow();
    resizeTo(page, { x: 179, y: 169, width: 380, height: 260 });
    page.tick(true);
    expect(page.sent).toEqual([
      {
        x: 179,
        y: 169,
        width: 380,
        height: 260,
        baseWidth: 380,
        baseHeight: 260,
        originKept: false,
      },
    ]);
  });
  it('compares each resize in place with the origin the host kept', () => {
    const page = openWindow();
    // each resize ends one pixel lower than the one before: the third is a move
    resizeTo(page, { x: 219, y: 128, width: 380, height: 260 });
    page.tick(true);
    resizeTo(page, { x: 219, y: 127, width: 400, height: 260 });
    page.tick(true);
    resizeTo(page, { x: 219, y: 126, width: 420, height: 260 });
    page.tick(true);
    expect(page.sent.map((message) => message.originKept)).toEqual([true, true, false]);
  });
  it('tells a move or a resize by the user at the next poll', () => {
    const page = openWindow();
    page.state.area = { x: 300, y: 200, width: 420, height: 280 };
    page.tick();
    page.state.area = { x: 300, y: 200, width: 500, height: 320 };
    page.tick();
    expect(page.sent).toEqual([
      {
        x: 300,
        y: 200,
        width: 420,
        height: 280,
        baseWidth: 420,
        baseHeight: 280,
        originKept: false,
      },
      // the frame is still the one the canvas was measured against
      {
        x: 300,
        y: 200,
        width: 500,
        height: 320,
        baseWidth: 420,
        baseHeight: 280,
        originKept: false,
      },
    ]);
  });
  it('tells nothing of a canvas a toolbar shrank before the window grows around it', () => {
    const page = openWindow();
    // the toolbar took 41 pixels of the canvas, the window has not grown yet
    page.state.barsMoving = true;
    page.state.area = { x: 219, y: 129, width: 420, height: 239 };
    page.tick();
    expect(page.sent).toEqual([]);
    // the window grew back around a drawing area left as it was
    page.state.barsMoving = false;
    page.state.area = { x: 219, y: 129, width: 420, height: 280 };
    page.tick();
    expect(page.sent).toEqual([]);
  });
  it('tells no drawing area without a size', () => {
    const page = openWindow();
    page.state.area = { x: 300, y: 200, width: 0, height: 0 };
    page.tick();
    expect(page.sent).toEqual([]);
  });
  it('tells a frame size of zero when the page shows no frame', () => {
    const state = { area: { x: 10, y: 20, width: 400, height: 300 } };
    const sent: DrawingAreaMessage[] = [];
    const tick = createDrawingAreaReporter({
      measure: () => state.area,
      frameSize: () => null,
      windowSized: { current: true },
      ownResize: { current: false },
      send: (message) => sent.push(message),
    });
    tick();
    expect(sent).toEqual([
      { x: 10, y: 20, width: 400, height: 300, baseWidth: 0, baseHeight: 0, originKept: false },
    ]);
  });
});
//=============================================================================
