//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Where the drawing area of a standalone figure window sits: in its page, and on screen.
// The figure Position names the bottom left corner of that area, so the window moves
// around it when a bar of the page appears or goes, or when the figure takes a new size.
//=============================================================================
// Bottom left corner of the canvas in the page, in CSS pixels.
export interface CanvasPlace {
  left: number;
  bottom: number;
}
//=============================================================================
// The corner of the canvas as it is, or as it will be once the window gives it `height`.
export function canvasPlaceOf(canvas: Element, height?: number): CanvasPlace {
  const rect = canvas.getBoundingClientRect();
  return { left: rect.left, bottom: height === undefined ? rect.bottom : rect.top + height };
}
//=============================================================================
// The move of the window, in CSS pixels with y downward, that keeps the bottom left corner
// of the canvas where it was on screen when that corner goes from `before` to `now` in the
// page. A window not placed yet (`before` is null) does not move.
export function canvasShift(
  before: CanvasPlace | null,
  now: CanvasPlace
): { shiftX: number; shiftY: number } {
  if (!before) return { shiftX: 0, shiftY: 0 };
  return { shiftX: before.left - now.left, shiftY: before.bottom - now.bottom };
}
//=============================================================================
// The drawing area on screen, as the page tells it to the host.
export interface DrawingAreaReport {
  x: number;
  y: number;
  width: number;
  height: number;
}
//=============================================================================
// True when the drawing area sits where the host was last told, give or take the pixel
// rounding of the display scale.
export function drawingAreaInPlace(
  reported: DrawingAreaReport | null,
  now: DrawingAreaReport
): boolean {
  if (!reported) return false;
  return Math.abs(reported.x - now.x) <= 2 && Math.abs(reported.y - now.y) <= 2;
}
//=============================================================================
// True when the window kept the inner size it had once it took the size of the figure,
// give or take a pixel: a canvas that changes inside it is moved by the page, not the user.
export function windowKeptSize(
  sized: { w: number; h: number } | null,
  inner: { w: number; h: number }
): boolean {
  return !!sized && Math.abs(inner.w - sized.w) <= 1 && Math.abs(inner.h - sized.h) <= 1;
}
//=============================================================================
// What the host is told once the page has given its window the size of the figure:
// 'none' when the drawing area is as the host knows it, 'size' when it kept its place
// with a new size (the host keeps the origin of the figure), 'place' when it sits elsewhere.
export type OwnResizeReport = 'none' | 'size' | 'place';
//=============================================================================
export function reportAfterOwnResize(
  reported: DrawingAreaReport | null,
  now: DrawingAreaReport
): OwnResizeReport {
  if (!reported || !drawingAreaInPlace(reported, now)) return 'place';
  return reported.width === now.width && reported.height === now.height ? 'none' : 'size';
}
//=============================================================================
// A report to the host. baseWidth and baseHeight are the size of the frame the page
// showed when it measured: the host drops a measure taken before the frame of a script
// resize reached the page. originKept tells a resize around a drawing area left in place.
export interface DrawingAreaMessage extends DrawingAreaReport {
  baseWidth: number;
  baseHeight: number;
  originKept: boolean;
}
//=============================================================================
export interface DrawingAreaReporterHost {
  // where the drawing area is on screen now
  measure: () => DrawingAreaReport;
  // the size of the frame the page shows
  frameSize: () => { width: number; height: number } | null;
  // false while the window does not have the size of the figure yet
  windowSized: { current: boolean };
  // true from the moment the page resizes its window until the host is told the result
  ownResize: { current: boolean };
  // true while a bar that appeared or went leaves the canvas off the size of the figure in
  // a window the page is about to resize: that canvas is no resize by the user
  barsMoving?: () => boolean;
  send: (message: DrawingAreaMessage) => void;
}
//=============================================================================
// Tells the host where the drawing area of a standalone window is: once when the window
// has the size of the figure, then when the user moves or resizes it, and after each
// resize the page drives itself. The poll and the resize event call it without argument;
// `painted` is true for the call made once such a resize is on screen.
export function createDrawingAreaReporter(
  host: DrawingAreaReporterHost
): (painted?: boolean) => void {
  let last = JSON.stringify(host.measure());
  let reported: DrawingAreaReport | null = null;
  return (painted = false) => {
    // Suppress until the window has been sized to the requested Position, so
    // the transient opening geometry is never written back as the Position.
    if (!host.windowSized.current) {
      last = JSON.stringify(host.measure());
      return;
    }
    // A resize this page drove is told once it is painted, not by the poll before.
    if (host.ownResize.current && !painted) return;
    // The poll can run between a bar change and the resize of the window that follows it.
    if (host.barsMoving?.()) return;
    const now = host.measure();
    if (now.width <= 0 || now.height <= 0) return;
    const key = JSON.stringify(now);
    let originKept = false;
    if (host.ownResize.current) {
      // The window was resized around its drawing area: the host learns the new size,
      // and a place it does not know, even when the resize event already saw them.
      host.ownResize.current = false;
      const report = reportAfterOwnResize(reported, now);
      if (report === 'none') {
        last = key;
        return;
      }
      originKept = report === 'size';
    } else if (reported && key === last) {
      // Report once after sizing (seed), then only on change: the engine reads
      // this as the figure's native geometry even when the window never moves.
      return;
    }
    last = key;
    // the origin the host keeps stays the one the next resize is compared with
    reported = originKept && reported ? { ...now, x: reported.x, y: reported.y } : now;
    const frame = host.frameSize();
    host.send({
      ...now,
      baseWidth: frame?.width ?? 0,
      baseHeight: frame?.height ?? 0,
      originKept,
    });
  };
}
//=============================================================================
interface ScreenView {
  screenX: number;
  screenY: number;
  innerHeight: number;
  screenHeight: number;
}
//=============================================================================
// Left edge of the drawing area on screen and the gap from its bottom edge to the bottom
// of the screen, in CSS pixels: the x and y of the figure Position. Without a canvas the
// client area of the window stands for it.
export function drawingAreaOrigin(
  view: ScreenView,
  canvas: { left: number; bottom: number } | null
): { x: number; y: number } {
  const left = canvas ? canvas.left : 0;
  const bottom = canvas ? canvas.bottom : view.innerHeight;
  return {
    x: Math.round(view.screenX + left),
    y: Math.max(0, Math.round(view.screenHeight - view.screenY - bottom)),
  };
}
//=============================================================================
