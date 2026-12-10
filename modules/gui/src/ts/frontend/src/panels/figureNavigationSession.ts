//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// One pan or zoom gesture on an axes: the page shows each step at once from the last
// frame the engine painted, and the engine follows with merged requests.
import { isEngineBusy } from '../desktop/engineSession';
import type { FigureAxesCamera, FigureDisplayListResult } from '../rpc/types';
import {
  gestureNavigation,
  limitsRequests,
  navigatesByLimits,
  panAxesCamera,
  zoomAxesCamera,
} from './figureLocalNavigation';
import {
  localAxesCamera,
  type FigureCameraOverride,
  type FigureLocalView,
} from './figureLocalView';
//=============================================================================
// Shortest time between two engine requests while a gesture is held.
export const FOLLOW_INTERVAL_MS = 100;
//=============================================================================
// What the figure panel lends a gesture to draw on its own.
export interface FigureLocalHost {
  // The last frame the engine painted.
  painted: () => FigureDisplayListResult | null;
  view: () => FigureLocalView | null;
  // Draws the painted frame under this view; null drops it.
  show: (view: FigureLocalView | null) => void;
  // The gesture that drew the view shown; a new gesture first sends what it holds.
  session?: FigureNavigationSession | null;
}
//=============================================================================
export interface FigureNavigationSession {
  // A drag of (dx, dy) pixels over an axes box `width` x `height` pixels.
  pan: (dx: number, dy: number, width: number, height: number) => void;
  // A zoom by `factor` about a focus in fractions of the axes box, or about its centre.
  zoom: (factor: number, focusXFrac?: number, focusYFrac?: number) => void;
  // Sends what is pending now; the replies are still followed.
  flush: () => void;
  // Drops what is pending and the view this gesture drew.
  cancel: () => void;
  // False once cancelled: later steps are ignored.
  alive: () => boolean;
  readonly axesHandle: number;
}
//=============================================================================
interface Options {
  host?: FigureLocalHost;
  axesHandle: number;
  action: (request: Record<string, unknown>) => Promise<unknown>;
  // Fields every request of the gesture carries, such as its history group.
  common?: Record<string, unknown>;
  onFailure?: () => void;
}
//=============================================================================
export function createFigureNavigationSession(options: Options): FigureNavigationSession {
  const { host, axesHandle } = options;
  let panX = 0,
    panY = 0,
    panWidth = 1,
    panHeight = 1,
    exponent = 0;
  let focus: [number, number] | null = null;
  // Limits the engine reaches with the requests sent, and the ones the page shows.
  let sentLimits: number[] | null = null,
    targetLimits: number[] | null = null,
    reverse: boolean[] = [false, false, false];
  let shown: FigureLocalView | null = null;
  let running = 0,
    lastSent = -Infinity,
    cancelled = false;
  let timer: ReturnType<typeof setTimeout> | undefined;

  // InteractionOptions of the axes in the frame painted last
  const navigation = () =>
    host?.painted()?.rotatableAxes?.find((axes) => axes.handle === axesHandle)?.navigation;
  const pending = () =>
    !!panX || !!panY || Math.abs(exponent) > 1e-10 || hasLimitsPending(sentLimits, targetLimits);
  const clearTimer = () => {
    if (timer !== undefined) clearTimeout(timer);
    timer = undefined;
  };
  const claim = () => {
    if (!host) return;
    if (host.session && host.session !== session) host.session.flush();
    host.session = session;
  };
  // Draws one step from the camera the page shows now.
  const step = (
    change: (camera: FigureAxesCamera) => FigureCameraOverride | null
  ): FigureAxesCamera | null => {
    if (!host) return null;
    const current = host.view();
    const camera = localAxesCamera(host.painted(), current, axesHandle);
    if (!camera) return null;
    const override = change(camera);
    if (!override) return camera;
    const kept = current?.axesHandle === axesHandle ? current.camera : undefined;
    shown = {
      axesHandle,
      azimuth: camera.view[0],
      elevation: camera.view[1],
      camera: { ...kept, ...override },
    };
    host.show(shown);
    return camera;
  };
  // Once the engine has every request and answered them all, its frame is the view shown.
  const settle = () => {
    if (running || timer !== undefined || pending()) return;
    sentLimits = targetLimits = null;
    if (host && shown && host.view() === shown) host.show(null);
    shown = null;
    if (host?.session === session) host.session = null;
  };
  const requests = (): Record<string, unknown>[] => {
    const list: Record<string, unknown>[] = [];
    if (sentLimits && targetLimits) {
      list.push(...limitsRequests(sentLimits, targetLimits, reverse));
      sentLimits = targetLimits.slice();
    }
    if (Math.abs(exponent) > 1e-10) {
      list.push({
        action: 'zoom',
        factor: Math.exp(exponent),
        ...(focus ? { focusXFrac: focus[0], focusYFrac: focus[1] } : {}),
      });
    }
    exponent = 0;
    if (panX || panY) {
      list.push({ action: 'pan', dxFrac: panX / panWidth, dyFrac: panY / panHeight });
    }
    panX = panY = 0;
    return list;
  };
  const send = () => {
    clearTimer();
    if (cancelled) return;
    const list = requests();
    if (!list.length) {
      settle();
      return;
    }
    lastSent = performance.now();
    for (const request of list) {
      running++;
      void options
        .action({ ...request, axesHandle, ...options.common, compactView: true })
        .catch(() => {
          if (cancelled) return;
          options.onFailure?.();
          cancel();
        })
        .finally(() => {
          running--;
          if (cancelled) return;
          schedule();
          settle();
        });
    }
  };
  // Held steps reach the engine one request at a time, at most every FOLLOW_INTERVAL_MS,
  // and not while it runs a command.
  const schedule = () => {
    if (cancelled || running || timer !== undefined || !pending()) return;
    const wait = lastSent + FOLLOW_INTERVAL_MS - performance.now();
    if (wait <= 0 && !isEngineBusy()) {
      send();
      return;
    }
    timer = setTimeout(
      () => {
        timer = undefined;
        schedule();
      },
      wait > 0 ? wait : FOLLOW_INTERVAL_MS
    );
  };
  const cancel = () => {
    if (cancelled) return;
    cancelled = true;
    clearTimer();
    panX = panY = exponent = 0;
    sentLimits = targetLimits = null;
    if (host && shown && host.view() === shown) host.show(null);
    shown = null;
    if (host?.session === session) host.session = null;
  };
  const session: FigureNavigationSession = {
    axesHandle,
    pan: (dx, dy, width, height) => {
      if (cancelled || !(width > 0) || !(height > 0) || (!dx && !dy)) return;
      claim();
      panX += dx;
      panY += dy;
      panWidth = width;
      panHeight = height;
      step((camera) =>
        panAxesCamera(camera, dx / width, dy / height, gestureNavigation(navigation(), 'pan'))
      );
      schedule();
    },
    zoom: (factor, focusXFrac, focusYFrac) => {
      if (cancelled || !(factor > 0) || !Number.isFinite(factor) || factor === 1) return;
      claim();
      let byLimits = false;
      step((camera) => {
        const options = gestureNavigation(navigation(), 'zoom');
        const change = zoomAxesCamera(camera, factor, focusXFrac, focusYFrac, options);
        // A zoom changing one dimension or bounded is sent as a zoom: the engine applies
        // the same rules.
        byLimits = navigatesByLimits(camera) && !!change?.limits && !options;
        if (!byLimits) return change;
        // Seen from above, the engine is asked for the limits the page shows.
        if (!sentLimits) {
          sentLimits = camera.limits.slice();
          reverse = camera.reverse.slice();
        }
        targetLimits = change!.limits!.slice();
        return change;
      });
      if (!byLimits) {
        exponent += Math.log(factor);
        focus =
          focusXFrac !== undefined && focusYFrac !== undefined ? [focusXFrac, focusYFrac] : null;
      }
      schedule();
    },
    flush: () => {
      if (cancelled) return;
      send();
    },
    cancel,
    alive: () => !cancelled,
  };
  return session;
}
//=============================================================================
function hasLimitsPending(from: number[] | null, to: number[] | null): boolean {
  if (!from || !to) return false;
  return from.some((value, k) => k < 4 && value !== to[k]);
}
//=============================================================================
