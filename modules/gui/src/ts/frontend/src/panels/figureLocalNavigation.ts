//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Pan and zoom steps computed on the page as the engine applies them, so the page can
// show a step at once and send the engine fewer, merged requests.
import type { FigureAxesCamera } from '../rpc/types';
import { solveAxesProjection } from './axesCamera';
import type { FigureCameraOverride } from './figureLocalView';
//=============================================================================
type Vec3 = [number, number, number];
const cross = (a: Vec3, b: Vec3): Vec3 => [
  a[1] * b[2] - a[2] * b[1],
  a[2] * b[0] - a[0] * b[2],
  a[0] * b[1] - a[1] * b[0],
];
const norm = (v: Vec3) => Math.hypot(v[0], v[1], v[2]);
//=============================================================================
// The engine navigates an axes seen from straight above by its limits, the others by
// their camera.
export function navigatesByLimits(camera: FigureAxesCamera): boolean {
  return Math.abs(camera.view[1] - 90) < 1e-9;
}
//=============================================================================
// A pan by fractions of the axes box, the pointer moving right and down for positive values.
export function panAxesCamera(
  camera: FigureAxesCamera,
  dxFrac: number,
  dyFrac: number
): FigureCameraOverride | null {
  if (!Number.isFinite(dxFrac) || !Number.isFinite(dyFrac)) return null;
  if (navigatesByLimits(camera)) {
    const limits = camera.limits.slice();
    const offsets = [-dxFrac, dyFrac];
    for (let k = 0; k < 2; k++) {
      const span = limits[2 * k + 1] - limits[2 * k];
      const shift = (camera.reverse[k] ? -1 : 1) * offsets[k] * span;
      limits[2 * k] += shift;
      limits[2 * k + 1] += shift;
    }
    return { limits };
  }
  // The camera and the limits move together along the screen axes, as the engine does.
  const solved = solveAxesProjection(camera, camera.view[0], camera.view[1]);
  const direction = [0, 1, 2].map((k) => (camera.reverse[k] ? -1 : 1));
  const position = solved.cameraPosition;
  const target = solved.cameraTarget;
  let forward: Vec3 = [0, 1, 2].map((k) => (target[k] - position[k]) * direction[k]) as Vec3;
  const distance = norm(forward);
  if (!(distance > 0) || !Number.isFinite(distance)) return null;
  forward = forward.map((value) => value / distance) as Vec3;
  let right = cross(forward, [0, 1, 2].map((k) => solved.cameraUpVector[k] * direction[k]) as Vec3);
  const length = norm(right);
  right = length === 0 ? [1, 0, 0] : (right.map((value) => value / length) as Vec3);
  const up = cross(right, forward);
  const delta = [0, 1, 2].map(
    (k) => distance * 0.2 * (-dxFrac * right[k] + dyFrac * up[k]) * direction[k]
  );
  const limits = camera.limits.map((value, i) => value + delta[Math.floor(i / 2)]);
  if (!limits.every(Number.isFinite)) return null;
  return {
    limits,
    cameraPosition: position.map((value, k) => value + delta[k]),
    cameraTarget: target.map((value, k) => value + delta[k]),
  };
}
//=============================================================================
// A zoom by `factor` (above 1 zooms in) about a focus given as fractions of the axes box
// from its top-left corner, or about the centre. A 3-D axes narrows its view angle instead.
export function zoomAxesCamera(
  camera: FigureAxesCamera,
  factor: number,
  focusXFrac?: number,
  focusYFrac?: number
): FigureCameraOverride | null {
  if (!(factor > 0) || !Number.isFinite(factor)) return null;
  if (navigatesByLimits(camera)) {
    const hasFocus = Number.isFinite(focusXFrac) && Number.isFinite(focusYFrac);
    const limits = camera.limits.slice();
    for (let k = 0; k < 2; k++) {
      const low = limits[2 * k];
      const high = limits[2 * k + 1];
      let anchor = (low + high) / 2;
      if (hasFocus) {
        let frac = k === 0 ? (focusXFrac as number) : 1 - (focusYFrac as number);
        frac = Math.min(Math.max(frac, 0), 1);
        if (camera.reverse[k]) frac = 1 - frac;
        anchor = low + frac * (high - low);
      }
      limits[2 * k] = anchor + (low - anchor) / factor;
      limits[2 * k + 1] = anchor + (high - anchor) / factor;
    }
    return { limits };
  }
  const solved = solveAxesProjection(camera, camera.view[0], camera.view[1]);
  const half = (solved.cameraViewAngle * Math.PI) / 360;
  const angle = (360 / Math.PI) * Math.atan(Math.tan(half) / factor);
  if (!Number.isFinite(angle)) return null;
  return { cameraViewAngle: Math.min(Math.max(angle, 1e-6), 180 - 1e-6) };
}
//=============================================================================
// Engine requests that take the limits of an axes seen from above from `from` to `to`
// when `to` is `from` zoomed and moved: one zoom about a focus when it can say it, else a
// zoom about the centre, then a pan for the rest.
export function limitsRequests(
  from: number[],
  to: number[],
  reverse: boolean[]
): Record<string, unknown>[] {
  const requests: Record<string, unknown>[] = [];
  const spanFrom = [from[1] - from[0], from[3] - from[2]];
  const spanTo = [to[1] - to[0], to[3] - to[2]];
  if (!spanFrom.every((span) => span > 0) || !spanTo.every((span) => span > 0)) return requests;
  let reached = from.slice(0, 4);
  const factor = spanFrom[0] / spanTo[0];
  if (Math.abs(factor - 1) > 1e-12) {
    // Fraction of the anchor the zoom keeps fixed, along the data direction.
    const fracs = [0, 1].map(
      (k) => ((to[2 * k] * factor - from[2 * k]) / (factor - 1) - from[2 * k]) / spanFrom[k]
    );
    const focused = fracs.every(
      (frac) => Number.isFinite(frac) && frac >= -1e-9 && frac <= 1 + 1e-9
    );
    const clamp = (value: number) => Math.min(Math.max(value, 0), 1);
    const dataFrac = [0, 1].map((k) => (focused ? clamp(fracs[k]) : 0.5));
    if (focused) {
      const focusX = reverse[0] ? 1 - dataFrac[0] : dataFrac[0];
      const focusY = 1 - (reverse[1] ? 1 - dataFrac[1] : dataFrac[1]);
      requests.push({ action: 'zoom', factor, focusXFrac: focusX, focusYFrac: focusY });
    } else {
      requests.push({ action: 'zoom', factor });
    }
    reached = [0, 1].flatMap((k) => {
      const anchor = from[2 * k] + dataFrac[k] * spanFrom[k];
      return [
        anchor + (from[2 * k] - anchor) / factor,
        anchor + (from[2 * k + 1] - anchor) / factor,
      ];
    });
  }
  const shift = [0, 1].map(
    (k) => (to[2 * k] + to[2 * k + 1] - reached[2 * k] - reached[2 * k + 1]) / 2
  );
  const span = [reached[1] - reached[0], reached[3] - reached[2]];
  if (shift.some((value, k) => Math.abs(value) > span[k] * 1e-12)) {
    const direction = [0, 1].map((k) => (reverse[k] ? -1 : 1));
    requests.push({
      action: 'pan',
      dxFrac: -shift[0] / (direction[0] * span[0]),
      dyFrac: shift[1] / (direction[1] * span[1]),
    });
  }
  return requests;
}
//=============================================================================
