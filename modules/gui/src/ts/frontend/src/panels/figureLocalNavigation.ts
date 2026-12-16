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
import type { AxesNavigation, FigureAxesCamera } from '../rpc/types';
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
// A zoom in keeps a span of at least 99 eps of the largest limit, centred where the
// zoom would have put it, as the engine does: past that, limits stop being distinct.
export function keepZoomSpan(low: number, high: number): [number, number] {
  const least = 99 * Number.EPSILON * Math.max(Math.abs(low), Math.abs(high));
  if (high - low >= least) return [low, high];
  const centre = (low + high) / 2;
  return [centre - least / 2, centre + least / 2];
}
//=============================================================================
// The navigation of one gesture outside the modes: the Dimensions of its interaction
// narrow the dimensions of the axes.
export function gestureNavigation(
  navigation: AxesNavigation | undefined,
  gesture: 'pan' | 'zoom' | 'region'
): AxesNavigation | undefined {
  if (!navigation) return navigation;
  const own =
    gesture === 'pan'
      ? navigation.panDimensions
      : gesture === 'zoom'
        ? navigation.zoomDimensions
        : navigation.regionDimensions;
  return own === undefined ? navigation : { ...navigation, dimensions: own };
}
//=============================================================================
// True when a pan or zoom changes dimension k (0 for x, 1 for y, 2 for z).
function movesDimension(navigation: AxesNavigation | undefined, k: number): boolean {
  return !navigation || navigation.dimensions.includes('xyz'[k]);
}
//=============================================================================
// Limits after a pan or zoom from `before`, as the engine applies InteractionOptions:
// a dimension left out keeps its limits, and a bounded view stays inside the outer
// limits (a view wider than them takes them).
export function navigationLimits(
  before: number[],
  after: number[],
  navigation: AxesNavigation | undefined,
  bounds: (number | null)[] | undefined
): number[] {
  if (!navigation) return after;
  const limits = after.slice();
  for (let k = 0; k < 2; k++) {
    if (!navigation.dimensions.includes(k === 0 ? 'x' : 'y')) {
      limits[2 * k] = before[2 * k];
      limits[2 * k + 1] = before[2 * k + 1];
      continue;
    }
    const low = bounds?.[2 * k];
    const high = bounds?.[2 * k + 1];
    if (typeof low !== 'number' || typeof high !== 'number' || !(high > low)) continue;
    const span = limits[2 * k + 1] - limits[2 * k];
    let shift = 0;
    if (span >= high - low) {
      limits[2 * k] = low;
      limits[2 * k + 1] = high;
    } else if (limits[2 * k] < low) {
      shift = low - limits[2 * k];
    } else if (limits[2 * k + 1] > high) {
      shift = high - limits[2 * k + 1];
    }
    limits[2 * k] += shift;
    limits[2 * k + 1] += shift;
  }
  return limits;
}
//=============================================================================
// A pan by fractions of the axes box, the pointer moving right and down for positive values.
export function panAxesCamera(
  camera: FigureAxesCamera,
  dxFrac: number,
  dyFrac: number,
  navigation?: AxesNavigation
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
    return { limits: navigationLimits(camera.limits, limits, navigation, navigation?.panBounds) };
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
  // A dimension left out of LimitsDimensions keeps its limits.
  const delta = [0, 1, 2].map((k) =>
    movesDimension(navigation, k)
      ? distance * 0.2 * (-dxFrac * right[k] + dyFrac * up[k]) * direction[k]
      : 0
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
// from its top-left corner, or about the centre. A 3-D axes narrows its view angle instead,
// or, when LimitsDimensions leaves a dimension out, zooms the others about their centre.
export function zoomAxesCamera(
  camera: FigureAxesCamera,
  factor: number,
  focusXFrac?: number,
  focusYFrac?: number,
  navigation?: AxesNavigation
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
      [limits[2 * k], limits[2 * k + 1]] = keepZoomSpan(
        anchor + (low - anchor) / factor,
        anchor + (high - anchor) / factor
      );
    }
    return {
      limits: navigationLimits(camera.limits, limits, navigation, navigation?.zoomBounds),
    };
  }
  // A 3-D zoom narrows the limits, the plot box keeping its size, about the point of the
  // box under the cursor (else about the centre of the limits).
  const limits = camera.limits.slice();
  const anchor = focusAnchor(camera, focusXFrac, focusYFrac);
  for (let k = 0; k < 3; k++) {
    if (!movesDimension(navigation, k)) continue;
    [limits[2 * k], limits[2 * k + 1]] = keepZoomSpan(
      anchor[k] + (limits[2 * k] - anchor[k]) / factor,
      anchor[k] + (limits[2 * k + 1] - anchor[k]) / factor
    );
  }
  return limits.every(Number.isFinite) ? { limits } : null;
}
//=============================================================================
// Point of the box under the cursor, at the depth of its centre, as the engine finds it:
// the box fills the axes along the screen extent of its corners, in data units scaled by
// the aspect ratio. An orthographic view with an automatic target only; any other view,
// or no cursor, keeps the centre of the limits.
function focusAnchor(camera: FigureAxesCamera, focusXFrac?: number, focusYFrac?: number): Vec3 {
  const limits = camera.limits;
  const centre: Vec3 = [0, 1, 2].map((k) => (limits[2 * k] + limits[2 * k + 1]) / 2) as Vec3;
  if (
    !Number.isFinite(focusXFrac) ||
    !Number.isFinite(focusYFrac) ||
    camera.perspective ||
    !camera.cameraTargetAuto ||
    !camera.cameraViewAngleAuto ||
    // the engine zooms a logarithmic axes about the centre of its limits
    (camera.logScale ?? []).some(Boolean)
  ) {
    return centre;
  }
  const aspect = camera.dataAspectRatio;
  // a reversed direction is drawn mirrored about the centre of its limits
  const mirror = (v: number[], flip: (value: number, k: number) => number): Vec3 =>
    v.map((value, k) => (camera.reverse[k] ? flip(value, k) : value)) as Vec3;
  const position = mirror(camera.cameraPosition, (value, k) => 2 * centre[k] - value);
  const target = mirror(camera.cameraTarget, (value, k) => 2 * centre[k] - value);
  const up = mirror(
    camera.cameraUpVector.map((value, k) => value / aspect[k]),
    (value) => -value
  );
  const forward = [0, 1, 2].map((k) => (target[k] - position[k]) / aspect[k]) as Vec3;
  const forwardNorm = norm(forward);
  if (!(forwardNorm > 0)) return centre;
  const f = forward.map((value) => value / forwardNorm) as Vec3;
  const r0 = cross(f, up);
  const rightNorm = norm(r0);
  if (!(rightNorm > 0)) return centre;
  const right = r0.map((value) => value / rightNorm) as Vec3;
  const upward = cross(right, f);
  const dot = (a: number[], b: number[]) => a[0] * b[0] + a[1] * b[1] + a[2] * b[2];
  const us: number[] = [];
  const vs: number[] = [];
  for (let corner = 0; corner < 8; corner++) {
    const point = [
      limits[corner & 4 ? 1 : 0] / aspect[0],
      limits[corner & 2 ? 3 : 2] / aspect[1],
      limits[corner & 1 ? 5 : 4] / aspect[2],
    ];
    us.push(dot(point, right));
    vs.push(dot(point, upward));
  }
  const middle = centre.map((value, k) => value / aspect[k]);
  const fx = Math.min(Math.max(focusXFrac as number, 0), 1);
  const fy = Math.min(Math.max(focusYFrac as number, 0), 1);
  const uMin = Math.min(...us);
  const vMax = Math.max(...vs);
  const du = uMin + fx * (Math.max(...us) - uMin) - dot(middle, right);
  const dv = vMax - fy * (vMax - Math.min(...vs)) - dot(middle, upward);
  return [0, 1, 2].map((k) => {
    let value = (middle[k] + du * right[k] + dv * upward[k]) * aspect[k];
    if (camera.reverse[k]) value = 2 * centre[k] - value;
    return Math.min(Math.max(value, limits[2 * k]), limits[2 * k + 1]);
  }) as Vec3;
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
