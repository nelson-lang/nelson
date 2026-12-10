//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { RotatableAxes } from '../rpc/types';
import { axesZoomAllowed, hitFigureAxes } from './figureAxes';
import { isFigureDrawingTarget } from './figureShortcuts';
import {
  createFigureNavigationSession,
  type FigureLocalHost,
  type FigureNavigationSession,
} from './figureNavigationSession';
//=============================================================================
interface Options {
  stage: HTMLElement;
  axes: () => RotatableAxes[] | undefined;
  selectAxes: (handle: number) => void;
  action: (request: Record<string, unknown>) => Promise<unknown>;
  // The figure is in zoom mode: its axes zoom even with their default interactions off.
  zoomMode?: () => boolean;
  refresh?: () => void;
  // Draws each step at once; without it the page waits for the engine frames.
  host?: FigureLocalHost;
}
//=============================================================================
interface PendingZoom {
  handle: number;
  exponent: number;
  focusXFrac: number;
  focusYFrac: number;
}
//=============================================================================
// Quiet time after the last wheel step that ends a wheel gesture.
const WHEEL_SETTLE_MS = 180;
//=============================================================================
// the zoom exponent a pixel of wheel or of trackpad pinch gives
const WHEEL_GAIN = 0.002;
const PINCH_GAIN = 0.01;
//=============================================================================
export function createFigureWheelZoom(options: Options) {
  let step: PendingZoom | null = null;
  let session: FigureNavigationSession | null = null;
  let frame: number | null = null,
    disposed = false;
  let settleTimer: ReturnType<typeof setTimeout> | undefined;
  // The wheel has no release: a quiet moment ends the gesture, so its last state reaches
  // the engine even while a command runs.
  const scheduleSettle = () => {
    if (settleTimer !== undefined) clearTimeout(settleTimer);
    settleTimer = setTimeout(() => {
      settleTimer = undefined;
      flush();
      options.refresh?.();
    }, WHEEL_SETTLE_MS);
  };
  const sessionFor = (handle: number): FigureNavigationSession => {
    // The same axes keeps its session, and so the pace of its requests, unless another
    // gesture has taken the view over since.
    const host = options.host;
    if (
      session?.alive() &&
      session.axesHandle === handle &&
      (!host?.session || host.session === session)
    ) {
      return session;
    }
    session?.flush();
    session = createFigureNavigationSession({ host, axesHandle: handle, action: options.action });
    return session;
  };
  // Wheel steps between two painted frames are drawn and sent as one.
  const apply = () => {
    if (frame !== null) cancelAnimationFrame(frame);
    frame = null;
    const zoom = step;
    step = null;
    if (!zoom || disposed || Math.abs(zoom.exponent) < 1e-10) return;
    sessionFor(zoom.handle).zoom(Math.exp(zoom.exponent), zoom.focusXFrac, zoom.focusYFrac);
  };
  const flush = () => {
    apply();
    session?.flush();
  };
  const wheel = (event: WheelEvent) => {
    // a trackpad pinch: the page zoom lock has prevented its default already
    const pinch = event.ctrlKey && !event.metaKey && !event.altKey;
    if (
      disposed ||
      (event.defaultPrevented && !pinch) ||
      (event.ctrlKey && !pinch) ||
      event.metaKey ||
      event.altKey ||
      !Number.isFinite(event.deltaY) ||
      !event.deltaY ||
      !isFigureDrawingTarget(event.target)
    )
      return;
    const rect = options.stage.getBoundingClientRect();
    const axis = hitFigureAxes(options.axes(), rect, event.clientX, event.clientY);
    if (!axis) return;
    // disableDefaultInteractivity turns the built-in wheel zoom off for this axes.
    if (!axesZoomAllowed(axis, !!options.zoomMode?.())) return;
    event.preventDefault();
    options.selectAxes(axis.handle);
    const unit = event.deltaMode === 1 ? 16 : event.deltaMode === 2 ? rect.height : 1;
    // Keep the point under the cursor fixed: anchor the zoom there (fraction of
    // the cursor inside the axes rectangle). Buttons omit the focus and zoom
    // about the centre instead.
    const [left, top, width, height] = axis.rect;
    const fx = rect.width > 0 ? (event.clientX - rect.left) / rect.width : 0.5;
    const fy = rect.height > 0 ? (event.clientY - rect.top) / rect.height : 0.5;
    const focusXFrac = width > 0 ? (fx - left) / width : 0.5;
    const focusYFrac = height > 0 ? (fy - top) / height : 0.5;
    if (step && step.handle !== axis.handle) apply();
    // the deltas of a pinch are a few pixels a step: they count more than a wheel's
    const gain = pinch ? PINCH_GAIN : WHEEL_GAIN;
    const exponent = (step?.exponent ?? 0) - event.deltaY * unit * gain;
    step = {
      handle: axis.handle,
      exponent: Math.max(-2, Math.min(2, exponent)),
      focusXFrac,
      focusYFrac,
    };
    if (frame === null) frame = requestAnimationFrame(apply);
    scheduleSettle();
  };
  return {
    wheel,
    flush,
    dispose: () => {
      disposed = true;
      step = null;
      session?.cancel();
      session = null;
      if (settleTimer !== undefined) clearTimeout(settleTimer);
      if (frame !== null) cancelAnimationFrame(frame);
    },
  };
}
//=============================================================================
