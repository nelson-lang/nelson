//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The projection of an axes, computed on the page exactly as the engine does it,
// so a view change can be drawn before the engine answers.
import type { FigureAxesCamera } from '../rpc/types';
//=============================================================================
type Vec3 = [number, number, number];
export type Mat4 = number[];
export interface AxesProjection {
  // Column-major, as the engine keeps them; projection is the undamped one.
  model: Mat4;
  projection: Mat4;
  // Projection for depth-buffered drawing: its depth row is slightly shrunk.
  depthProjection: Mat4;
  // Pixels of the whole surface, bottom-left origin; frameViewport is inside its frame.
  viewport: [number, number, number, number];
  frameViewport: [number, number, number, number];
  cameraPosition: Vec3;
  cameraTarget: Vec3;
  cameraUpVector: Vec3;
  cameraViewAngle: number;
  renderedAs2D: boolean;
}
//=============================================================================
const DEFAULT_CAMERA_VIEW_ANGLE = 6.60861036031192;
const PROJECTION_CLIP_MARGIN = 0.01;
const DEPTH_PROJECTION_CLIP_EXPANSION = 100.0;
const DEPTH_SHRINK = 1.0 - 1e-5;
//=============================================================================
const norm3 = (v: Vec3): number => Math.sqrt(v[0] * v[0] + v[1] * v[1] + v[2] * v[2]);
const dot3 = (a: Vec3, b: Vec3): number => a[0] * b[0] + a[1] * b[1] + a[2] * b[2];
const cross3 = (a: Vec3, b: Vec3): Vec3 => [
  a[1] * b[2] - a[2] * b[1],
  a[2] * b[0] - a[0] * b[2],
  a[0] * b[1] - a[1] * b[0],
];
//=============================================================================
function normalized3(v: Vec3): Vec3 | null {
  const n = norm3(v);
  if (!Number.isFinite(n) || n <= 0) return null;
  return [v[0] / n, v[1] / n, v[2] / n];
}
//=============================================================================
function aspectScale(dataAspectRatio: number[]): Vec3 {
  const dar = dataAspectRatio;
  const valid =
    dar.length >= 3 && dar.slice(0, 3).every((value) => Number.isFinite(value) && value > 0);
  return valid ? [dar[0], dar[1], dar[2]] : [1, 1, 1];
}
//=============================================================================
// Data aspect ratio of a 3-D view: an automatic one follows the limits.
function viewDataAspectRatio(state: FigureAxesCamera, elevation: number): number[] {
  if (!state.dataAspectRatioAuto || elevation === 90) return state.dataAspectRatio;
  const limits = state.limits;
  const spans = [limits[1] - limits[0], limits[3] - limits[2], limits[5] - limits[4]].map((span) =>
    span > 0 ? span : 1.0
  );
  const overMinimum = (values: number[]): number[] => {
    const minimum = Math.min(...values.map((value) => Math.max(value, 1e-12)));
    return values.map((value) => value / minimum);
  };
  if (state.plotBoxAspectRatioAuto) {
    const minimum = Math.min(...spans);
    return spans.map((span) => span / minimum);
  }
  const box = overMinimum(state.plotBoxAspectRatio.slice(0, 3));
  return overMinimum(spans.map((span, k) => span / box[k]));
}
//=============================================================================
function rerange(range: [number, number], span: number): void {
  const mean = (range[0] + range[1]) / 2.0;
  range[0] = mean - span / 2.0;
  range[1] = mean + span / 2.0;
}
//=============================================================================
function expandRange(range: [number, number], factor: number): void {
  const span = range[1] - range[0];
  if (!Number.isFinite(span) || span <= 0) return;
  rerange(range, span * factor);
}
//=============================================================================
// The view angle spans the extent that fills the axes first; a tie goes to the width.
function viewAngleSpansWidth(xSpan: number, ySpan: number, width: number, height: number) {
  return xSpan * height >= ySpan * width * (1.0 - 5e-3);
}
//=============================================================================
function cameraViewAngleForSpan(span: number, distance: number, fallback: number): number {
  if (!Number.isFinite(span) || span <= 0 || !Number.isFinite(distance) || distance <= 0) {
    return fallback;
  }
  const angle = (360.0 / Math.PI) * Math.atan(span / (2.0 * distance));
  return Number.isFinite(angle) && angle > 0 && angle < 180 ? angle : fallback;
}
//=============================================================================
// An automatic up vector collinear with the viewing direction is replaced by a world axis.
function resolveDegenerateUpVector(
  up: Vec3,
  target: Vec3,
  position: Vec3,
  dataAspectRatio: number[]
): void {
  // the angle is the one shown: the data box scaled by its aspect ratio
  const aspect = aspectScale(dataAspectRatio);
  const forward = normalized3([
    (target[0] - position[0]) / aspect[0],
    (target[1] - position[1]) / aspect[1],
    (target[2] - position[2]) / aspect[2],
  ]);
  if (!forward) return;
  const upNorm = norm3(up);
  const cosAngle = upNorm > 0 ? dot3(up, forward) / upNorm : 0.0;
  if (upNorm > 0 && Math.abs(cosAngle) <= 0.9999) return;
  const candidates: Vec3[] = [
    [0, 0, 1],
    [0, 1, 0],
    [1, 0, 0],
  ];
  for (const axis of candidates) {
    if (Math.abs(dot3(axis, forward)) <= 0.9999) {
      up[0] = axis[0];
      up[1] = axis[1];
      up[2] = axis[2];
      if (axis[1] !== 0.0 && forward[2] > 0.0) up[1] = -up[1];
      return;
    }
  }
}
//=============================================================================
function autoCameraViewAngle(
  limits: number[],
  position: Vec3,
  target: Vec3,
  up: Vec3,
  dataAspectRatio: number[],
  axisPosition: number[],
  perspective: boolean,
  fillsHeight = false
): number {
  const dar = aspectScale(dataAspectRatio);
  const scaled = (v: Vec3): Vec3 => [v[0] / dar[0], v[1] / dar[1], v[2] / dar[2]];
  const eye = scaled(position);
  const center = scaled(target);
  const rawForward: Vec3 = [center[0] - eye[0], center[1] - eye[1], center[2] - eye[2]];
  const distance = norm3(rawForward);
  const forward = normalized3(rawForward);
  if (!Number.isFinite(distance) || distance <= 0 || !forward) return DEFAULT_CAMERA_VIEW_ANGLE;
  const right = normalized3(cross3(forward, scaled(up)));
  if (!right) return DEFAULT_CAMERA_VIEW_ANGLE;
  const trueUp = normalized3(cross3(right, forward));
  if (!trueUp) return DEFAULT_CAMERA_VIEW_ANGLE;
  // The view is centred on the camera axis: it reaches the farthest corner of the box on each
  // side, as an offset (orthographic) or as a slope from the camera (perspective).
  let xReach = 0;
  let yReach = 0;
  for (let corner = 0; corner < 8; corner++) {
    const relative: Vec3 = [
      limits[corner & 4 ? 1 : 0] / dar[0] - eye[0],
      limits[corner & 2 ? 3 : 2] / dar[1] - eye[1],
      limits[corner & 1 ? 5 : 4] / dar[2] - eye[2],
    ];
    let x = Math.abs(dot3(relative, right));
    let y = Math.abs(dot3(relative, trueUp));
    if (perspective) {
      const depth = dot3(relative, forward);
      if (!(depth > 0)) continue;
      x *= distance / depth;
      y *= distance / depth;
    }
    xReach = Math.max(xReach, x);
    yReach = Math.max(yReach, y);
  }
  const xSpan = 2 * xReach;
  const ySpan = 2 * yReach;
  let width = 1.0;
  let height = 1.0;
  if (
    axisPosition.length >= 4 &&
    Number.isFinite(axisPosition[2]) &&
    Number.isFinite(axisPosition[3]) &&
    axisPosition[2] > 0 &&
    axisPosition[3] > 0
  ) {
    width = axisPosition[2];
    height = axisPosition[3];
  }
  // A perspective stretched to the axes box frames its height: the width follows.
  const span = !fillsHeight && viewAngleSpansWidth(xSpan, ySpan, width, height) ? xSpan : ySpan;
  return cameraViewAngleForSpan(span, distance, DEFAULT_CAMERA_VIEW_ANGLE);
}
//=============================================================================
function wrapAngle(angle: number): number {
  if (angle > 180.0) return angle - 360.0;
  if (angle < -180.0) return angle + 360.0;
  return angle;
}
//=============================================================================
// x less the nearest multiple of y.
function remainder(x: number, y: number): number {
  return x - Math.round(x / y) * y;
}
//=============================================================================
// Camera properties the engine derives from the view while their mode is automatic.
function solveCamera(
  state: FigureAxesCamera,
  rawAzimuth: number,
  rawElevation: number,
  dataAspectRatio: number[]
): { position: Vec3; target: Vec3; up: Vec3; viewAngle: number } {
  const azimuth = wrapAngle(rawAzimuth);
  const elevation = wrapAngle(rawElevation);
  const azimuthRadians = (azimuth * Math.PI) / 180.0;
  const elevationRadians = (elevation * Math.PI) / 180.0;
  const limits = state.limits;
  // The automatic position looks at the centre of the box, wherever a manual target is.
  const center: Vec3 = [
    (limits[0] + limits[1]) / 2.0,
    (limits[2] + limits[3]) / 2.0,
    (limits[4] + limits[5]) / 2.0,
  ];
  const target: Vec3 = state.cameraTargetAuto
    ? center
    : [state.cameraTarget[0], state.cameraTarget[1], state.cameraTarget[2]];
  let position: Vec3 = [state.cameraPosition[0], state.cameraPosition[1], state.cameraPosition[2]];
  if (state.cameraPositionAuto) {
    const xmax = Math.max(Math.abs(limits[0] - center[0]), Math.abs(limits[1] - center[0]));
    const ymax = Math.max(Math.abs(limits[2] - center[1]), Math.abs(limits[3] - center[1]));
    const zmax = Math.max(Math.abs(limits[4] - center[2]), Math.abs(limits[5] - center[2]));
    const dar = aspectScale(dataAspectRatio);
    // Ten times the half diagonal of the data box in aspect-scaled units.
    const r =
      10.0 *
      Math.sqrt(
        Math.pow(xmax / dar[0], 2) + Math.pow(ymax / dar[1], 2) + Math.pow(zmax / dar[2], 2)
      );
    if (azimuth === 0 && (elevation === 90 || elevation === -90)) {
      position = [
        (limits[0] + limits[1]) / 2.0,
        (limits[2] + limits[3]) / 2.0,
        center[2] + (elevation > 0 ? 1.0 : -1.0) * r * dar[2],
      ];
    } else {
      position = [
        Math.cos(elevationRadians) * Math.sin(azimuthRadians) * r * dar[0] + center[0],
        -Math.cos(elevationRadians) * Math.cos(azimuthRadians) * r * dar[1] + center[1],
        Math.sin(elevationRadians) * r * dar[2] + center[2],
      ];
    }
    for (let k = 0; k < 3; k++) {
      if (state.reverse[k]) position[k] = 2 * center[k] - position[k];
    }
  }
  let up: Vec3 = [state.cameraUpVector[0], state.cameraUpVector[1], state.cameraUpVector[2]];
  if (state.cameraUpVectorAuto) {
    if (elevation === 90 || elevation === -90) {
      // straight up or down, the top of the screen is the y direction turned by the azimuth,
      // in data units; an azimuth whose whole degrees are a quarter turn gives the unit axis
      // it lands on
      const sign = elevation > 0 ? 1 : -1;
      const wholeDegrees = Math.trunc(remainder(azimuth, 360));
      if (wholeDegrees % 90 === 0) {
        const quarters = wholeDegrees / 90;
        up = [
          quarters === 1 ? -sign : quarters === -1 ? sign : 0,
          quarters === 0 ? sign : Math.abs(quarters) === 2 ? -sign : 0,
          0,
        ];
      } else {
        up = [
          -sign * Math.sin(azimuthRadians) * (limits[1] - limits[0]),
          sign * Math.cos(azimuthRadians) * (limits[3] - limits[2]),
          0,
        ];
      }
    } else {
      // up in data units: a reversed z points it down, the drawing keeps z up
      up = [0, 0, state.reverse[2] ? -1 : 1];
    }
    resolveDegenerateUpVector(up, target, position, dataAspectRatio);
  }
  const viewAngle = state.cameraViewAngleAuto
    ? autoCameraViewAngle(
        limits,
        position,
        target,
        up,
        dataAspectRatio,
        state.layoutPosition,
        state.perspective,
        state.perspective && state.dataAspectRatioAuto && state.plotBoxAspectRatioAuto
      )
    : state.cameraViewAngle;
  return { position, target, up, viewAngle };
}
//=============================================================================
function lookAt(eye: Vec3, center: Vec3, upVector: Vec3): Mat4 {
  let f: Vec3 = [center[0] - eye[0], center[1] - eye[1], center[2] - eye[2]];
  const fnorm = norm3(f);
  f = [f[0] / fnorm, f[1] / fnorm, f[2] / fnorm];
  const upnorm = norm3(upVector);
  const up: Vec3 = [upVector[0] / upnorm, upVector[1] / upnorm, upVector[2] / upnorm];
  let s = cross3(f, up);
  if (norm3(s) < 1e-9) {
    // Up parallel to the viewing direction: use the world axis least aligned with it.
    let aux: Vec3 = [0, 0, 1];
    if (Math.abs(f[0]) <= Math.abs(f[1]) && Math.abs(f[0]) <= Math.abs(f[2])) {
      aux = [1, 0, 0];
    } else if (Math.abs(f[1]) <= Math.abs(f[2])) {
      aux = [0, 1, 0];
    }
    s = cross3(f, aux);
  }
  // A unit side vector: an oblique up vector must not shrink the view across it.
  const snorm = norm3(s);
  s = [s[0] / snorm, s[1] / snorm, s[2] / snorm];
  const u = cross3(s, f);
  const model = new Array<number>(16).fill(0);
  model[0] = s[0];
  model[4] = s[1];
  model[8] = s[2];
  model[12] = -dot3(s, eye);
  model[1] = u[0];
  model[5] = u[1];
  model[9] = u[2];
  model[13] = -dot3(u, eye);
  model[2] = -f[0];
  model[6] = -f[1];
  model[10] = -f[2];
  model[14] = dot3(f, eye);
  model[15] = 1;
  return model;
}
//=============================================================================
function orthographic(bounds: number[]): Mat4 {
  const [left, right, bottom, top, near, far] = bounds;
  const projection = new Array<number>(16).fill(0);
  projection[0] = 2 / (right - left);
  projection[5] = 2 / (top - bottom);
  projection[10] = -2 / (far - near);
  projection[12] = -(right + left) / (right - left);
  projection[13] = -(top + bottom) / (top - bottom);
  projection[14] = -(far + near) / (far - near);
  projection[15] = 1;
  return projection;
}
//=============================================================================
function frustum(bounds: number[]): Mat4 {
  const [left, right, bottom, top, near, far] = bounds;
  const projection = new Array<number>(16).fill(0);
  projection[0] = (2.0 * near) / (right - left);
  projection[5] = (2.0 * near) / (top - bottom);
  projection[8] = (right + left) / (right - left);
  projection[9] = (top + bottom) / (top - bottom);
  projection[10] = -(far + near) / (far - near);
  projection[11] = -1.0;
  projection[14] = (-2.0 * far * near) / (far - near);
  return projection;
}
//=============================================================================
// Data point to pixels of the frame (bottom-left origin) and clip depth, as the engine.
export function projectToPixels(
  model: Mat4,
  projection: Mat4,
  viewport: number[],
  x: number,
  y: number,
  z: number
): [number, number, number] {
  const xv = model[0] * x + model[4] * y + model[8] * z + model[12];
  const yv = model[1] * x + model[5] * y + model[9] * z + model[13];
  const zv = model[2] * x + model[6] * y + model[10] * z + model[14];
  const w = projection[3] * xv + projection[7] * yv + projection[11] * zv + projection[15];
  if (w <= 0.0) return [viewport[0] - viewport[2], viewport[1] - viewport[3], 2.0];
  const xc = (projection[0] * xv + projection[4] * yv + projection[8] * zv + projection[12]) / w;
  const yc = (projection[1] * xv + projection[5] * yv + projection[9] * zv + projection[13]) / w;
  const zc = (projection[2] * xv + projection[6] * yv + projection[10] * zv + projection[14]) / w;
  return [
    viewport[0] + ((1 + xc) / 2.0) * viewport[2],
    viewport[1] + ((1 + yc) / 2.0) * viewport[3],
    zc,
  ];
}
//=============================================================================
function wholePixel(value: number): number {
  return Math.floor(value + 0.5 + 1e-9);
}
//=============================================================================
// Box between the whole pixels nearest to its edges, a half going away from zero.
function pixelBox(
  x: number,
  y: number,
  width: number,
  height: number
): [number, number, number, number] {
  const nearest = (value: number): number => Math.sign(value) * Math.round(Math.abs(value));
  const left = nearest(x);
  const bottom = nearest(y);
  return [left, bottom, nearest(x + width) - left, nearest(y + height) - bottom];
}
//=============================================================================
// Installs the projection on the axes box, widened to the overflow a zoomed camera shows.
function finishViewport(
  state: FigureAxesCamera,
  model: Mat4,
  bounds: number[],
  perspective: boolean,
  renderedAs2D: boolean
): {
  projection: Mat4;
  viewport: [number, number, number, number];
  frameViewport: [number, number, number, number];
} {
  // A 3-D box fills the axes between whole pixels, a half rounding up; the edges of every
  // viewport then go to the nearest whole pixel, as the engine draws them.
  const p = state.position;
  const position = renderedAs2D
    ? p
    : [
        wholePixel(p[0]),
        wholePixel(p[1]),
        wholePixel(p[0] + p[2]) - wholePixel(p[0]),
        wholePixel(p[1] + p[3]) - wholePixel(p[1]),
      ];
  const install = (): Mat4 => (perspective ? frustum(bounds) : orthographic(bounds));
  let projection = install();
  let viewport = pixelBox(position[0], position[1], position[2], position[3]);
  const limits = state.limits;
  let bx0 = Infinity;
  let by0 = Infinity;
  let bx1 = -Infinity;
  let by1 = -Infinity;
  for (let corner = 0; corner < 8 && limits.length >= 6; corner++) {
    const [px, py, depth] = projectToPixels(
      model,
      projection,
      viewport,
      limits[corner & 1 ? 1 : 0],
      limits[corner & 2 ? 3 : 2],
      limits[corner & 4 ? 5 : 4]
    );
    if (depth > 1.5 || !Number.isFinite(px) || !Number.isFinite(py)) continue;
    bx0 = Math.min(bx0, px);
    bx1 = Math.max(bx1, px);
    by0 = Math.min(by0, py);
    by1 = Math.max(by1, py);
  }
  const x0 = position[0];
  const y0 = position[1];
  const x1 = position[0] + position[2];
  const y1 = position[1] + position[3];
  const overflow =
    Number.isFinite(bx0) &&
    Number.isFinite(by0) &&
    position[2] > 0 &&
    position[3] > 0 &&
    (bx0 < x0 - 0.5 || by0 < y0 - 0.5 || bx1 > x1 + 0.5 || by1 > y1 + 0.5);
  if (overflow) {
    // The viewport grows to the overflow kept inside the frame, never below the axes box.
    const vx0 = Math.min(x0, Math.max(0.0, bx0));
    const vy0 = Math.min(y0, Math.max(0.0, by0));
    const vx1 = Math.max(x1, Math.min(state.frame[0], bx1));
    const vy1 = Math.max(y1, Math.min(state.frame[1], by1));
    const remap = (lo: number, hi: number, p0: number, pw: number, v0: number, vw: number) => {
      const span = hi - lo;
      const low = lo + ((v0 - p0) * span) / pw;
      return [low, low + (span * vw) / pw];
    };
    [bounds[0], bounds[1]] = remap(bounds[0], bounds[1], x0, position[2], vx0, vx1 - vx0);
    [bounds[2], bounds[3]] = remap(bounds[2], bounds[3], y0, position[3], vy0, vy1 - vy0);
    projection = install();
    viewport = pixelBox(vx0, vy0, vx1 - vx0, vy1 - vy0);
  }
  return {
    projection,
    frameViewport: viewport,
    viewport: [
      viewport[0] + state.offset[0],
      viewport[1] + state.offset[1],
      viewport[2],
      viewport[3],
    ],
  };
}
//=============================================================================
// Projection of an axes seen from (azimuth, elevation), every other property as painted.
export function solveAxesProjection(
  state: FigureAxesCamera,
  azimuth: number,
  elevation: number
): AxesProjection {
  const dataAspectRatio = viewDataAspectRatio(state, elevation);
  const camera = solveCamera(state, azimuth, elevation, dataAspectRatio);
  const dar = aspectScale(dataAspectRatio);
  const scale: Vec3 = [1.0 / dar[0], 1.0 / dar[1], 1.0 / dar[2]];
  const limits = state.limits;
  // a perspective camera looking straight down still shows the box in depth; a top view turned
  // by its azimuth or by an up vector set by hand is a 3-D view
  let renderedAs2D =
    Math.abs(elevation - 90.0) < 1e-9 &&
    Math.abs(remainder(azimuth, 360)) < 1e-9 &&
    state.cameraUpVectorAuto &&
    !state.perspective;
  if (!state.cameraPositionAuto) {
    const dx = camera.position[0] - camera.target[0];
    const dy = camera.position[1] - camera.target[1];
    const dz = camera.position[2] - camera.target[2];
    renderedAs2D =
      dz > 0 && Math.sqrt(dx * dx + dy * dy) <= 1e-9 * Math.abs(dz) && !state.perspective;
  }
  const scaled = (v: Vec3): Vec3 => [v[0] * scale[0], v[1] * scale[1], v[2] * scale[2]];
  let model: Mat4;
  if (renderedAs2D) {
    // a reversed z puts the camera below the data: the view itself stays the same
    const position: Vec3 = [camera.position[0], camera.position[1], camera.position[2]];
    if (state.reverse[2]) position[2] = 2 * camera.target[2] - position[2];
    model = lookAt(scaled(position), scaled(camera.target), scaled(camera.up));
  } else {
    // Camera properties are in axes coordinates: only reversed directions are mirrored.
    const mirrored = (point: Vec3): Vec3 =>
      point.map((value, k) =>
        state.reverse[k] ? limits[2 * k] + limits[2 * k + 1] - value : value
      ) as Vec3;
    const up = camera.up.map((value, k) => (state.reverse[k] ? -value : value)) as Vec3;
    model = lookAt(scaled(mirrored(camera.position)), scaled(mirrored(camera.target)), scaled(up));
  }
  for (let row = 0; row < 4; row++) {
    model[row] *= scale[0];
    model[4 + row] *= scale[1];
    model[8 + row] *= scale[2];
  }
  const xRange: [number, number] = [Infinity, -Infinity];
  const yRange: [number, number] = [Infinity, -Infinity];
  const zRange: [number, number] = [Infinity, -Infinity];
  for (let corner = 0; corner < 8; corner++) {
    const x = limits[corner & 4 ? 1 : 0];
    const y = limits[corner & 2 ? 3 : 2];
    const z = limits[corner & 1 ? 5 : 4];
    const xv = model[0] * x + model[4] * y + model[8] * z + model[12];
    const yv = model[1] * x + model[5] * y + model[9] * z + model[13];
    const zv = model[2] * x + model[6] * y + model[10] * z + model[14];
    xRange[0] = Math.min(xRange[0], xv);
    xRange[1] = Math.max(xRange[1], xv);
    yRange[0] = Math.min(yRange[0], yv);
    yRange[1] = Math.max(yRange[1], yv);
    zRange[0] = Math.min(zRange[0], zv);
    zRange[1] = Math.max(zRange[1], zv);
  }
  if (zRange[0] === zRange[1]) {
    zRange[0] = zRange[1] - 1;
    zRange[1] = zRange[1] + 1;
  }
  // Depth span of the real data box, kept from before the aspect refit below.
  const zRawMin = zRange[0];
  const zRawMax = zRange[1];
  const position = state.position;
  const angleSpansWidth = viewAngleSpansWidth(
    xRange[1] - xRange[0],
    yRange[1] - yRange[0],
    position[2],
    position[3]
  );
  const manualViewAngle = !state.cameraViewAngleAuto;
  const manualAspect = !state.dataAspectRatioAuto || !state.plotBoxAspectRatioAuto;
  if (manualAspect || manualViewAngle) {
    const xratio = (xRange[1] - xRange[0]) / position[2];
    const yratio = (yRange[1] - yRange[0]) / position[3];
    const maxratio = Math.max(xratio, yratio);
    rerange(xRange, maxratio * position[2]);
    rerange(yRange, maxratio * position[3]);
    rerange(zRange, maxratio * position[3]);
  }
  const finish = (bounds: number[], perspective: boolean): AxesProjection => {
    const { projection, viewport, frameViewport } = finishViewport(
      state,
      model,
      bounds,
      perspective,
      renderedAs2D
    );
    const depthProjection = projection.slice();
    for (let column = 0; column < 4; column++) depthProjection[column * 4 + 2] *= DEPTH_SHRINK;
    return {
      model,
      projection,
      depthProjection,
      viewport,
      frameViewport,
      cameraPosition: camera.position,
      cameraTarget: camera.target,
      cameraUpVector: camera.up,
      cameraViewAngle: camera.viewAngle,
      renderedAs2D,
    };
  };
  if (!renderedAs2D && state.perspective) {
    // An automatic aspect and view angle stretch the view to the axes box, in perspective too.
    const stretch =
      manualAspect || manualViewAngle || !(yRange[1] - yRange[0] > 0)
        ? 0
        : (xRange[1] - xRange[0]) / (yRange[1] - yRange[0]);
    const bounds = perspectiveBounds(
      camera.viewAngle,
      zRawMin,
      zRawMax,
      angleSpansWidth,
      state,
      stretch
    );
    if (bounds) return finish(bounds, true);
  }
  // The depth range must still hold the whole data box after the aspect refit.
  zRange[0] = Math.min(zRange[0], zRawMin);
  zRange[1] = Math.max(zRange[1], zRawMax);
  expandRange(zRange, DEPTH_PROJECTION_CLIP_EXPANSION);
  // A manual target is the screen centre: the box is fitted around it, not around itself.
  if (!state.cameraTargetAuto) {
    xRange[1] = (xRange[1] - xRange[0]) * 0.5;
    xRange[0] = -xRange[1];
    yRange[1] = (yRange[1] - yRange[0]) * 0.5;
    yRange[0] = -yRange[1];
  }
  if (manualViewAngle) {
    // A manual angle zooms relative to the angle an automatic one would take for this camera,
    // which frames the box as the fitted ranges above do.
    let autoAngle = autoCameraViewAngle(
      limits,
      camera.position,
      camera.target,
      camera.up,
      dataAspectRatio,
      state.layoutPosition,
      false
    );
    // A top view is seen from its camera as it stands: the angle that frames the fitted ranges
    // from there, which an automatic angle only stretches to fill the axes.
    if (renderedAs2D) {
      const from = scaled(camera.position);
      const to = scaled(camera.target);
      const distance = Math.hypot(from[0] - to[0], from[1] - to[1], from[2] - to[2]);
      if (distance > 0 && yRange[1] > yRange[0]) {
        autoAngle = (2 * Math.atan((0.5 * (yRange[1] - yRange[0])) / distance) * 180) / Math.PI;
      }
    }
    const manualAngle = camera.viewAngle;
    if (
      Number.isFinite(manualAngle) &&
      manualAngle > 0 &&
      manualAngle < 180 &&
      Number.isFinite(autoAngle) &&
      autoAngle > 0 &&
      autoAngle < 180
    ) {
      const zoom =
        Math.tan((manualAngle * Math.PI) / 360.0) / Math.tan((autoAngle * Math.PI) / 360.0);
      if (Number.isFinite(zoom) && zoom > 0) {
        const xCenter = 0.5 * (xRange[0] + xRange[1]);
        const yCenter = 0.5 * (yRange[0] + yRange[1]);
        const xHalf = 0.5 * (xRange[1] - xRange[0]) * zoom;
        const yHalf = 0.5 * (yRange[1] - yRange[0]) * zoom;
        xRange[0] = xCenter - xHalf;
        xRange[1] = xCenter + xHalf;
        yRange[0] = yCenter - yHalf;
        yRange[1] = yCenter + yHalf;
      }
    }
  }
  return finish([xRange[0], xRange[1], yRange[0], yRange[1], -zRange[1], -zRange[0]], false);
}
//=============================================================================
// Frustum of a perspective axes, or null when the scene is behind the camera.
function perspectiveBounds(
  cameraViewAngle: number,
  zMappedMin: number,
  zMappedMax: number,
  angleSpansWidth: boolean,
  state: FigureAxesCamera,
  stretch: number
): number[] | null {
  let viewAngle = cameraViewAngle;
  if (!Number.isFinite(viewAngle) || viewAngle <= 0 || viewAngle >= 180) {
    viewAngle = DEFAULT_CAMERA_VIEW_ANGLE;
  }
  // View space looks down -z: the farthest data point is at -zMappedMin.
  let farDist = -zMappedMin;
  let nearDist = -zMappedMax;
  if (!Number.isFinite(farDist) || farDist <= 0) return null;
  if (!Number.isFinite(nearDist) || nearDist <= 0) nearDist = farDist * 1e-3;
  nearDist *= 1.0 - PROJECTION_CLIP_MARGIN;
  farDist *= 1.0 + PROJECTION_CLIP_MARGIN;
  if (nearDist < farDist * 1e-6) nearDist = farDist * 1e-6;
  if (!(farDist > nearDist)) return null;
  const position = state.position;
  const aspect =
    position.length >= 4 && Number.isFinite(position[3]) && position[3] > 0
      ? position[2] / position[3]
      : 1.0;
  let tanHalfAngle = Math.tan((viewAngle * Math.PI) / 360.0);
  // The automatic angle spans the limiting extent; the frustum is defined by its height.
  if (angleSpansWidth && state.cameraViewAngleAuto) tanHalfAngle /= aspect;
  let halfHeight = nearDist * tanHalfAngle;
  let halfWidth = halfHeight * aspect;
  if (stretch > 0 && Number.isFinite(stretch)) {
    // The angle spans the height; the width keeps the ratio of the box seen orthographically.
    tanHalfAngle = Math.tan((viewAngle * Math.PI) / 360.0);
    halfHeight = nearDist * tanHalfAngle;
    halfWidth = nearDist * tanHalfAngle * stretch;
  }
  if (
    !Number.isFinite(halfHeight) ||
    halfHeight <= 0 ||
    !Number.isFinite(halfWidth) ||
    halfWidth <= 0
  ) {
    return null;
  }
  return [-halfWidth, halfWidth, -halfHeight, halfHeight, nearDist, farDist];
}
//=============================================================================
export function multiplyMatrices(a: Mat4, b: Mat4): Mat4 {
  const result = new Array<number>(16);
  for (let col = 0; col < 4; col++) {
    for (let row = 0; row < 4; row++) {
      let sum = 0;
      for (let k = 0; k < 4; k++) sum += a[k * 4 + row] * b[col * 4 + k];
      result[col * 4 + row] = sum;
    }
  }
  return result;
}
//=============================================================================
// Inverse of an affine matrix (last row 0 0 0 1), or null when it is singular.
function invertAffine(m: Mat4): Mat4 | null {
  const a = m[0];
  const b = m[4];
  const c = m[8];
  const d = m[1];
  const e = m[5];
  const f = m[9];
  const g = m[2];
  const h = m[6];
  const i = m[10];
  const det = a * (e * i - f * h) - b * (d * i - f * g) + c * (d * h - e * g);
  if (!Number.isFinite(det) || det === 0) return null;
  const inverse = new Array<number>(16).fill(0);
  inverse[0] = (e * i - f * h) / det;
  inverse[4] = (c * h - b * i) / det;
  inverse[8] = (b * f - c * e) / det;
  inverse[1] = (f * g - d * i) / det;
  inverse[5] = (a * i - c * g) / det;
  inverse[9] = (c * d - a * f) / det;
  inverse[2] = (d * h - e * g) / det;
  inverse[6] = (b * g - a * h) / det;
  inverse[10] = (a * e - b * d) / det;
  inverse[12] = -(inverse[0] * m[12] + inverse[4] * m[13] + inverse[8] * m[14]);
  inverse[13] = -(inverse[1] * m[12] + inverse[5] * m[13] + inverse[9] * m[14]);
  inverse[14] = -(inverse[2] * m[12] + inverse[6] * m[13] + inverse[10] * m[14]);
  inverse[15] = 1;
  return inverse;
}
//=============================================================================
// Moves the model matrix of an object drawn under the painted camera to another view:
// whatever the object adds to the axes transform (its origin, a transform group) is kept.
export function carryModelToView(
  objectModel: Mat4,
  paintedModel: Mat4,
  viewModel: Mat4
): Mat4 | null {
  const inverse = invertAffine(paintedModel);
  if (!inverse) return null;
  return multiplyMatrices(viewModel, multiplyMatrices(inverse, objectModel));
}
//=============================================================================
// Inverse of any 4x4 matrix (column-major), or null when it is singular.
export function invertMatrix(m: Mat4): Mat4 | null {
  const inverse = new Array<number>(16);
  inverse[0] =
    m[5] * m[10] * m[15] -
    m[5] * m[11] * m[14] -
    m[9] * m[6] * m[15] +
    m[9] * m[7] * m[14] +
    m[13] * m[6] * m[11] -
    m[13] * m[7] * m[10];
  inverse[4] =
    -m[4] * m[10] * m[15] +
    m[4] * m[11] * m[14] +
    m[8] * m[6] * m[15] -
    m[8] * m[7] * m[14] -
    m[12] * m[6] * m[11] +
    m[12] * m[7] * m[10];
  inverse[8] =
    m[4] * m[9] * m[15] -
    m[4] * m[11] * m[13] -
    m[8] * m[5] * m[15] +
    m[8] * m[7] * m[13] +
    m[12] * m[5] * m[11] -
    m[12] * m[7] * m[9];
  inverse[12] =
    -m[4] * m[9] * m[14] +
    m[4] * m[10] * m[13] +
    m[8] * m[5] * m[14] -
    m[8] * m[6] * m[13] -
    m[12] * m[5] * m[10] +
    m[12] * m[6] * m[9];
  inverse[1] =
    -m[1] * m[10] * m[15] +
    m[1] * m[11] * m[14] +
    m[9] * m[2] * m[15] -
    m[9] * m[3] * m[14] -
    m[13] * m[2] * m[11] +
    m[13] * m[3] * m[10];
  inverse[5] =
    m[0] * m[10] * m[15] -
    m[0] * m[11] * m[14] -
    m[8] * m[2] * m[15] +
    m[8] * m[3] * m[14] +
    m[12] * m[2] * m[11] -
    m[12] * m[3] * m[10];
  inverse[9] =
    -m[0] * m[9] * m[15] +
    m[0] * m[11] * m[13] +
    m[8] * m[1] * m[15] -
    m[8] * m[3] * m[13] -
    m[12] * m[1] * m[11] +
    m[12] * m[3] * m[9];
  inverse[13] =
    m[0] * m[9] * m[14] -
    m[0] * m[10] * m[13] -
    m[8] * m[1] * m[14] +
    m[8] * m[2] * m[13] +
    m[12] * m[1] * m[10] -
    m[12] * m[2] * m[9];
  inverse[2] =
    m[1] * m[6] * m[15] -
    m[1] * m[7] * m[14] -
    m[5] * m[2] * m[15] +
    m[5] * m[3] * m[14] +
    m[13] * m[2] * m[7] -
    m[13] * m[3] * m[6];
  inverse[6] =
    -m[0] * m[6] * m[15] +
    m[0] * m[7] * m[14] +
    m[4] * m[2] * m[15] -
    m[4] * m[3] * m[14] -
    m[12] * m[2] * m[7] +
    m[12] * m[3] * m[6];
  inverse[10] =
    m[0] * m[5] * m[15] -
    m[0] * m[7] * m[13] -
    m[4] * m[1] * m[15] +
    m[4] * m[3] * m[13] +
    m[12] * m[1] * m[7] -
    m[12] * m[3] * m[5];
  inverse[14] =
    -m[0] * m[5] * m[14] +
    m[0] * m[6] * m[13] +
    m[4] * m[1] * m[14] -
    m[4] * m[2] * m[13] -
    m[12] * m[1] * m[6] +
    m[12] * m[2] * m[5];
  inverse[3] =
    -m[1] * m[6] * m[11] +
    m[1] * m[7] * m[10] +
    m[5] * m[2] * m[11] -
    m[5] * m[3] * m[10] -
    m[9] * m[2] * m[7] +
    m[9] * m[3] * m[6];
  inverse[7] =
    m[0] * m[6] * m[11] -
    m[0] * m[7] * m[10] -
    m[4] * m[2] * m[11] +
    m[4] * m[3] * m[10] +
    m[8] * m[2] * m[7] -
    m[8] * m[3] * m[6];
  inverse[11] =
    -m[0] * m[5] * m[11] +
    m[0] * m[7] * m[9] +
    m[4] * m[1] * m[11] -
    m[4] * m[3] * m[9] -
    m[8] * m[1] * m[7] +
    m[8] * m[3] * m[5];
  inverse[15] =
    m[0] * m[5] * m[10] -
    m[0] * m[6] * m[9] -
    m[4] * m[1] * m[10] +
    m[4] * m[2] * m[9] +
    m[8] * m[1] * m[6] -
    m[8] * m[2] * m[5];
  const det = m[0] * inverse[0] + m[1] * inverse[4] + m[2] * inverse[8] + m[3] * inverse[12];
  if (!Number.isFinite(det) || det === 0) return null;
  return inverse.map((value) => value / det);
}
//=============================================================================
