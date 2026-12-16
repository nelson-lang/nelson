//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// A view the page draws by itself: the frame the engine painted, seen from another
// azimuth and elevation, or with other limits and camera, without asking the engine.
import type { DrawPrimitive, FigureAxesCamera, FigureDisplayListResult } from '../rpc/types';
import {
  carryModelToView,
  invertMatrix,
  multiplyMatrices,
  projectToPixels,
  solveAxesProjection,
  type AxesProjection,
} from './axesCamera';
import { AXES_PART, layoutAxesDecorations, type AxesDecorationLayout } from './axesDecorations';
//=============================================================================
// Camera properties a pan or a zoom set, as absolute values: limits in axes
// coordinates (log decades on a log axis), the others as the axes properties.
export interface FigureCameraOverride {
  limits?: number[];
  cameraPosition?: number[];
  cameraTarget?: number[];
  cameraViewAngle?: number;
}
//=============================================================================
export interface FigureLocalView {
  axesHandle: number;
  azimuth: number;
  elevation: number;
  // Set by a pan or a zoom; the properties it does not name stay as painted.
  camera?: FigureCameraOverride;
}
// Row-major 2-D affine map of page pixels: x' = a x + b y + c, y' = d x + e y + f.
type PageAffine = [number, number, number, number, number, number];
//=============================================================================
function cameraOf(
  frame: FigureDisplayListResult,
  axesHandle: number
): { camera: FigureAxesCamera; index: number } | null {
  const cameras = frame.axesCameras ?? [];
  // The last entry wins: an axes painted twice keeps its final transform.
  for (let index = cameras.length - 1; index >= 0; index--) {
    if (cameras[index].handle === axesHandle) return { camera: cameras[index], index };
  }
  return null;
}
//=============================================================================
// The camera of an axes as the page shows it: the painted one under the local view.
export function localAxesCamera(
  painted: FigureDisplayListResult | null,
  view: FigureLocalView | null,
  axesHandle: number
): FigureAxesCamera | null {
  const found = painted ? cameraOf(painted, axesHandle) : null;
  if (!found) return null;
  if (!view || view.axesHandle !== axesHandle) return found.camera;
  return { ...overrideCamera(found.camera, view.camera), view: [view.azimuth, view.elevation] };
}
//=============================================================================
// The camera state with the properties a gesture set, each then in manual mode.
export function overrideCamera(
  camera: FigureAxesCamera,
  override: FigureCameraOverride | undefined
): FigureAxesCamera {
  if (!override) return camera;
  return {
    ...camera,
    ...(override.limits ? { limits: override.limits } : {}),
    ...(override.cameraPosition
      ? { cameraPosition: override.cameraPosition, cameraPositionAuto: false }
      : {}),
    ...(override.cameraTarget
      ? { cameraTarget: override.cameraTarget, cameraTargetAuto: false }
      : {}),
    ...(override.cameraViewAngle !== undefined
      ? { cameraViewAngle: override.cameraViewAngle, cameraViewAngleAuto: false }
      : {}),
  };
}
//=============================================================================
// Moves the items drawn under one camera to the solved view; the others are kept as is.
// Without `solved`, only their model changes, to `viewModel`.
function carryItems<T extends { model: number[]; projection: number[]; viewport: number[] }>(
  items: T[] | undefined,
  first: number,
  end: number,
  camera: FigureAxesCamera,
  viewModel: number[],
  solved?: AxesProjection
): T[] | undefined {
  if (!items?.length || first >= items.length) return items;
  return items.map((item, index) => {
    if (index < first || index >= end) return item;
    const model = carryModelToView(item.model, camera.model, viewModel);
    if (!model) return item;
    return solved
      ? { ...item, model, projection: solved.depthProjection, viewport: solved.viewport }
      : { ...item, model };
  });
}
//=============================================================================
const blobBytes = (blob: string | Uint8Array): Uint8Array => {
  if (typeof blob !== 'string') return blob;
  const decoded = atob(blob);
  const bytes = new Uint8Array(decoded.length);
  for (let i = 0; i < decoded.length; i++) bytes[i] = decoded.charCodeAt(i);
  return bytes;
};
// Float32 values of a blob, copied so the result is aligned and owned.
const blobFloats = (blob: string | Uint8Array): Float32Array => {
  const bytes = blobBytes(blob);
  return new Float32Array(bytes.slice(0, bytes.byteLength - (bytes.byteLength % 4)).buffer);
};
//=============================================================================
// Maps a page pixel with its clip-space depth, as painted, to the pixel and depth it
// falls on under the solved view; null for a point that has no position to carry.
type PixelCarrier = (x: number, y: number, depth: number) => [number, number, number] | null;
// Null when the camera cannot be inverted.
function pixelCarrier(camera: FigureAxesCamera, solved: AxesProjection): PixelCarrier | null {
  const inverse = invertMatrix(multiplyMatrices(camera.projection, camera.model));
  if (!inverse) return null;
  const frameHeight = camera.frame[1];
  const offsetX = camera.offset[0];
  const offsetBottom = camera.offset[1];
  const offsetTop = camera.offset[2] ?? 0;
  const viewport = camera.viewport;
  return (x, y, depth) => {
    // Behind the camera when painted: it has no position to carry.
    if (!(depth <= 1.5) || viewport[2] <= 0 || viewport[3] <= 0) return null;
    const a = x - offsetX;
    const b = frameHeight - (y - offsetTop);
    const nx = ((a - (viewport[0] - offsetX)) / viewport[2]) * 2 - 1;
    const ny = ((b - (viewport[1] - offsetBottom)) / viewport[3]) * 2 - 1;
    const w = inverse[3] * nx + inverse[7] * ny + inverse[11] * depth + inverse[15];
    if (!Number.isFinite(w) || w === 0) return null;
    const dx = (inverse[0] * nx + inverse[4] * ny + inverse[8] * depth + inverse[12]) / w;
    const dy = (inverse[1] * nx + inverse[5] * ny + inverse[9] * depth + inverse[13]) / w;
    const dz = (inverse[2] * nx + inverse[6] * ny + inverse[10] * depth + inverse[14]) / w;
    const pixel = projectToPixels(
      solved.model,
      solved.projection,
      solved.frameViewport,
      dx,
      dy,
      dz
    );
    if (pixel[2] > 1.5) return null;
    return [pixel[0] + offsetX, frameHeight - pixel[1] + offsetTop, pixel[2]];
  };
}
//=============================================================================
// A child of the turned axes, moved to where its points fall under the solved view.
function carryChild(primitive: DrawPrimitive, carry: PixelCarrier): DrawPrimitive {
  if (primitive.kind === 'text') {
    const anchor = primitive.anchor;
    if (!anchor || anchor.length < 3) return primitive;
    const moved = carry(anchor[0], anchor[1], anchor[2]);
    if (!moved) return primitive;
    return {
      ...primitive,
      x: primitive.x + moved[0] - anchor[0],
      y: primitive.y + moved[1] - anchor[1],
      anchor: moved,
    };
  }
  if (primitive.kind === 'line') {
    const depths = primitive.depths;
    if (!depths || depths.length < 2) return primitive;
    const start = carry(primitive.x1, primitive.y1, depths[0]);
    const end = carry(primitive.x2, primitive.y2, depths[1]);
    if (!start || !end) return primitive;
    return {
      ...primitive,
      x1: start[0],
      y1: start[1],
      x2: end[0],
      y2: end[1],
      depths: [start[2], end[2]],
    };
  }
  if (!primitive.depthsB64) return primitive;
  const depths = blobFloats(primitive.depthsB64);
  if (primitive.kind === 'points') {
    // 20 bytes per marker: x, y and radius as float32, then two colours.
    const data = blobBytes(primitive.data).slice();
    if (data.byteLength < depths.length * 20) return primitive;
    const view = new DataView(data.buffer);
    for (let i = 0; i < depths.length; i++) {
      const moved = carry(
        view.getFloat32(i * 20, true),
        view.getFloat32(i * 20 + 4, true),
        depths[i]
      );
      if (!moved) continue;
      view.setFloat32(i * 20, moved[0], true);
      view.setFloat32(i * 20 + 4, moved[1], true);
      depths[i] = moved[2];
    }
    return { ...primitive, data, depthsB64: new Uint8Array(depths.buffer) };
  }
  if (
    primitive.kind === 'polyline' ||
    primitive.kind === 'polygon' ||
    primitive.kind === 'segments'
  ) {
    const points = blobFloats(primitive.pointsB64);
    if (points.length < depths.length * 2) return primitive;
    for (let i = 0; i < depths.length; i++) {
      const moved = carry(points[2 * i], points[2 * i + 1], depths[i]);
      if (!moved) continue;
      points[2 * i] = moved[0];
      points[2 * i + 1] = moved[1];
      depths[i] = moved[2];
    }
    return {
      ...primitive,
      pointsB64: new Uint8Array(points.buffer),
      depthsB64: new Uint8Array(depths.buffer),
    };
  }
  return primitive;
}
//=============================================================================
// Swaps the decorations the engine drew for one axes with the ones laid out for the view.
// A part keeps the place of its first painted primitive; clip brackets stay where they are.
function relayDecorations(
  primitives: DrawPrimitive[],
  axesHandle: number,
  layout: AxesDecorationLayout | null,
  width: number,
  height: number,
  carry: PixelCarrier | null
): DrawPrimitive[] {
  const out: DrawPrimitive[] = [];
  const placed = new Set<number>();
  const tagged = (primitive: DrawPrimitive, part: number): DrawPrimitive => ({
    ...primitive,
    axes: axesHandle,
    part,
  });
  let firstOfAxes = -1;
  let afterDecorations = -1;
  for (const primitive of primitives) {
    const part = primitive.axes === axesHandle ? (primitive.part ?? 0) : 0;
    if (part !== 0 && firstOfAxes < 0) firstOfAxes = out.length;
    if (part === AXES_PART.children && carry) {
      out.push(carryChild(primitive, carry));
      continue;
    }
    if (
      !layout ||
      part < AXES_PART.background ||
      part > AXES_PART.labelZ ||
      primitive.kind.startsWith('clip')
    ) {
      out.push(primitive);
      continue;
    }
    if (part >= AXES_PART.labelX) {
      const label = layout.labels.get(part);
      out.push(label && primitive.kind === 'text' ? { ...primitive, ...label } : primitive);
      continue;
    }
    if (!placed.has(part)) {
      placed.add(part);
      for (const item of layout.parts.get(part) ?? []) out.push(tagged(item, part));
    }
    afterDecorations = out.length;
  }
  // A part the engine had nothing to draw for: under the data for the background and
  // the grid, over it and unclipped for the lines and the ticks.
  const under: DrawPrimitive[] = [];
  const over: DrawPrimitive[] = [];
  for (let part = AXES_PART.background; layout && part <= AXES_PART.ticksZ; part++) {
    const items = placed.has(part) ? [] : (layout.parts.get(part) ?? []);
    if (!items.length) continue;
    const target = part <= AXES_PART.grid ? under : over;
    for (const item of items) target.push(tagged(item, part));
  }
  if (over.length) {
    const at = afterDecorations >= 0 ? afterDecorations : out.length;
    out.splice(
      at,
      0,
      { kind: 'clipSave' },
      { kind: 'clip', x: 0, y: 0, w: width, h: height },
      ...over,
      { kind: 'clipRestore' }
    );
  }
  if (under.length) out.splice(firstOfAxes >= 0 ? firstOfAxes : 0, 0, ...under);
  return out;
}
//=============================================================================
// The painted frame seen from `view`, or null when it does not describe that axes. New
// limits move the axes linkaxes or linkprop ties to it as well, in the dimensions they
// share, as the engine will.
export function viewFigureLocally(
  painted: FigureDisplayListResult,
  view: FigureLocalView
): FigureDisplayListResult | null {
  const shown = viewOneAxesLocally(painted, view);
  const limits = view.camera?.limits;
  const linked = painted.rotatableAxes?.find((axes) => axes.handle === view.axesHandle)?.linked;
  const source = cameraOf(painted, view.axesHandle)?.camera;
  if (!shown || !limits || !linked?.length || !source) return shown;
  let frame = shown;
  for (const link of linked) {
    const target = cameraOf(frame, link.handle)?.camera;
    const moved = target ? linkedAxesLimits(source, target, limits, link.dimensions) : null;
    if (!target || !moved) continue;
    frame =
      viewOneAxesLocally(frame, {
        axesHandle: link.handle,
        azimuth: target.view[0],
        elevation: target.view[1],
        camera: { limits: moved },
      }) ?? frame;
  }
  return frame;
}
//=============================================================================
// The limits of a linked axes once `source` takes `limits`: the shared dimensions follow
// when both rulers have the same scale; null when nothing changes.
export function linkedAxesLimits(
  source: FigureAxesCamera,
  target: FigureAxesCamera,
  limits: number[],
  dimensions: string
): number[] | null {
  const moved = target.limits.slice();
  let changed = false;
  for (let k = 0; k < 3; k++) {
    if (!dimensions.includes('xyz'[k])) continue;
    if (!!source.logScale?.[k] !== !!target.logScale?.[k]) continue;
    for (const j of [2 * k, 2 * k + 1]) {
      if (Number.isFinite(limits[j]) && limits[j] !== moved[j]) {
        moved[j] = limits[j];
        changed = true;
      }
    }
  }
  return changed ? moved : null;
}
//=============================================================================
function viewOneAxesLocally(
  painted: FigureDisplayListResult,
  view: FigureLocalView
): FigureDisplayListResult | null {
  const found = cameraOf(painted, view.axesHandle);
  if (!found) return null;
  const { camera, index } = found;
  const override = view.camera;
  const sameView = camera.view[0] === view.azimuth && camera.view[1] === view.elevation;
  if (!override && sameView) return painted;
  // New limits of a plot seen from above: the flat picture is moved and scaled.
  if (
    override?.limits &&
    sameView &&
    camera.flat &&
    !override.cameraPosition &&
    !override.cameraTarget &&
    override.cameraViewAngle === undefined
  ) {
    return viewFlatLocally(painted, index, camera, override.limits);
  }
  const state = overrideCamera(camera, override);
  const solved = solveAxesProjection(state, view.azimuth, view.elevation);
  // Vertices of a reversed axis are mirrored about the painted limits: new limits shift them.
  const carried = { ...solved, model: multiplyMatrices(solved.model, mirrorShift(camera, state)) };
  const next = painted.axesCameras?.[index + 1];
  const layout = layoutAxesDecorations(
    override?.limits ? decorationsWithin(camera, state) : camera,
    solved,
    view.azimuth,
    view.elevation
  );
  return {
    ...painted,
    primitives: relayDecorations(
      painted.primitives,
      view.axesHandle,
      layout,
      painted.width,
      painted.height,
      pixelCarrier(camera, carried)
    ),
    webglMeshes: carryItems(
      painted.webglMeshes,
      camera.meshMark,
      next ? next.meshMark : Infinity,
      camera,
      carried.model,
      solved
    ),
    surfaceGrids: carryItems(
      painted.surfaceGrids,
      camera.gridMark,
      next ? next.gridMark : Infinity,
      camera,
      carried.model,
      solved
    ),
    rotatableAxes: painted.rotatableAxes?.map((axes) =>
      axes.handle === view.axesHandle
        ? { ...axes, view: [view.azimuth, view.elevation] as [number, number] }
        : axes
    ),
    // The camera of the turned axes describes the frame as shown.
    axesCameras: painted.axesCameras?.map((entry, k) =>
      k === index
        ? {
            ...entry,
            limits: state.limits,
            model: carried.model,
            projection: solved.projection,
            viewport: solved.viewport,
            view: [view.azimuth, view.elevation],
            flat: solved.renderedAs2D,
          }
        : entry
    ),
  };
}
//=============================================================================
// Column-major translation that moves the vertices of reversed axes, mirrored about the
// painted limits, to where the limits of `state` mirror them.
function mirrorShift(painted: FigureAxesCamera, state: FigureAxesCamera): number[] {
  const matrix = [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1];
  for (let k = 0; k < 3; k++) {
    if (!painted.reverse[k]) continue;
    const shift =
      state.limits[2 * k] +
      state.limits[2 * k + 1] -
      painted.limits[2 * k] -
      painted.limits[2 * k + 1];
    if (Number.isFinite(shift)) matrix[12 + k] = shift;
  }
  return matrix;
}
//=============================================================================
// The decorations of `state`: ticks move with the vertices and those past the limits go.
function decorationsWithin(painted: FigureAxesCamera, state: FigureAxesCamera): FigureAxesCamera {
  const decorations = painted.decorations;
  if (!decorations) return state;
  const rulers = decorations.rulers.map((ruler, k) => {
    const low = state.limits[2 * k];
    const high = state.limits[2 * k + 1];
    const shift = painted.reverse[k]
      ? low + high - painted.limits[2 * k] - painted.limits[2 * k + 1]
      : 0;
    const tolerance = Math.abs(high - low) * 1e-9;
    const kept = (t: number) => t >= low - tolerance && t <= high + tolerance;
    const ticks: number[] = [];
    const labels: string[] = [];
    const labelWidths: number[] = [];
    const labelHeights: number[] = [];
    ruler.ticks.forEach((tick, index) => {
      const moved = tick + shift;
      if (!kept(moved)) return;
      ticks.push(moved);
      if (!ruler.labels.length) return;
      const which = index % ruler.labels.length;
      labels.push(ruler.labels[which]);
      labelWidths.push(ruler.labelWidths[which] ?? 0);
      labelHeights.push(ruler.labelHeights[which] ?? 0);
    });
    const minorTicks = ruler.minorTicks.map((tick) => tick + shift).filter(kept);
    return { ...ruler, ticks, minorTicks, labels, labelWidths, labelHeights };
  });
  return { ...state, decorations: { ...decorations, rulers } };
}
//=============================================================================
// A plot seen from above under new limits: its data and grid are scaled and moved within
// the axes box, the box, ticks and labels stay as painted until the engine frame comes.
function viewFlatLocally(
  painted: FigureDisplayListResult,
  index: number,
  camera: FigureAxesCamera,
  limits: number[]
): FigureDisplayListResult | null {
  const target = camera.limits.map((value, k) => (Number.isFinite(limits[k]) ? limits[k] : value));
  if (![0, 1, 2].every((k) => target[2 * k + 1] > target[2 * k])) return null;
  if (![0, 1, 2].every((k) => camera.limits[2 * k + 1] > camera.limits[2 * k])) return null;
  // Vertex of the new view to the vertex painted at the same place. The vertices of a
  // reversed axis are mirrored about the limits.
  const transform = [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1];
  for (let k = 0; k < 3; k++) {
    const b0 = camera.limits[2 * k];
    const b1 = camera.limits[2 * k + 1];
    const t0 = target[2 * k];
    const t1 = target[2 * k + 1];
    const scale = (b1 - b0) / (t1 - t0);
    const mirror = camera.reverse[k] ? t0 + t1 - b0 - b1 : 0;
    transform[5 * k] = scale;
    transform[12 + k] = b0 + (mirror - t0) * scale;
  }
  const viewModel = multiplyMatrices(camera.model, transform);
  const frameViewport = [
    camera.viewport[0] - camera.offset[0],
    camera.viewport[1] - camera.offset[1],
    camera.viewport[2],
    camera.viewport[3],
  ];
  const toPage = (model: number[], x: number, y: number, z: number): [number, number] => {
    const pixel = projectToPixels(model, camera.projection, frameViewport, x, y, z);
    return [pixel[0] + camera.offset[0], camera.frame[1] - pixel[1] + (camera.offset[2] ?? 0)];
  };
  const [x0, x1, y0, y1, z0] = camera.limits;
  const corners: [number, number, number][] = [
    [x0, y0, z0],
    [x1, y0, z0],
    [x0, y1, z0],
  ];
  const affine = affineFromPoints(
    corners.map(([x, y, z]) => toPage(camera.model, x, y, z)),
    corners.map(([x, y, z]) => toPage(viewModel, x, y, z))
  );
  if (!affine) return null;
  const position = camera.position;
  const box = {
    kind: 'clip' as const,
    x: position[0] + camera.offset[0],
    y: camera.frame[1] - position[1] - position[3] + (camera.offset[2] ?? 0),
    w: position[2],
    h: position[3],
  };
  const next = painted.axesCameras?.[index + 1];
  return {
    ...painted,
    primitives: moveFlatPrimitives(painted.primitives, camera, affine, box),
    webglMeshes: carryItems(
      painted.webglMeshes,
      camera.meshMark,
      next ? next.meshMark : Infinity,
      camera,
      viewModel
    ),
    surfaceGrids: carryItems(
      painted.surfaceGrids,
      camera.gridMark,
      next ? next.gridMark : Infinity,
      camera,
      viewModel
    ),
    axesCameras: painted.axesCameras?.map((entry, k) =>
      k === index ? { ...entry, limits: target, model: viewModel } : entry
    ),
  };
}
//=============================================================================
// The affine map that sends three page points to three others; null when they are aligned.
function affineFromPoints(from: [number, number][], to: [number, number][]): PageAffine | null {
  const u1 = [from[1][0] - from[0][0], from[1][1] - from[0][1]];
  const u2 = [from[2][0] - from[0][0], from[2][1] - from[0][1]];
  const w1 = [to[1][0] - to[0][0], to[1][1] - to[0][1]];
  const w2 = [to[2][0] - to[0][0], to[2][1] - to[0][1]];
  const det = u1[0] * u2[1] - u2[0] * u1[1];
  if (!Number.isFinite(det) || Math.abs(det) < 1e-9) return null;
  const a = (w1[0] * u2[1] - w2[0] * u1[1]) / det;
  const b = (w2[0] * u1[0] - w1[0] * u2[0]) / det;
  const d = (w1[1] * u2[1] - w2[1] * u1[1]) / det;
  const e = (w2[1] * u1[0] - w1[1] * u2[0]) / det;
  const c = to[0][0] - (a * from[0][0] + b * from[0][1]);
  const f = to[0][1] - (d * from[0][0] + e * from[0][1]);
  const map: PageAffine = [a, b, c, d, e, f];
  return map.every(Number.isFinite) ? map : null;
}
//=============================================================================
// Data and grid of a flat axes moved by `affine`; the grid, and the data when the axes
// clips them, are kept inside the axes box.
function moveFlatPrimitives(
  primitives: DrawPrimitive[],
  camera: FigureAxesCamera,
  affine: PageAffine,
  box: Extract<DrawPrimitive, { kind: 'clip' }>
): DrawPrimitive[] {
  const out: DrawPrimitive[] = [];
  let inBox = false;
  for (const primitive of primitives) {
    const part = primitive.axes === camera.handle ? (primitive.part ?? 0) : 0;
    const grid = part === AXES_PART.grid;
    const data = part === AXES_PART.children;
    const boxed = grid || (data && camera.clipping);
    if (boxed !== inBox) {
      out.push(boxed ? { kind: 'clipSave' } : { kind: 'clipRestore' });
      if (boxed) out.push(box);
      inBox = boxed;
    }
    out.push(grid || data ? moveFlatPrimitive(primitive, affine, grid) : primitive);
  }
  if (inBox) out.push({ kind: 'clipRestore' });
  return out;
}
//=============================================================================
// One flat primitive moved by `affine`. A grid line keeps its extent across the box and
// only moves along the axis it marks.
function moveFlatPrimitive(
  primitive: DrawPrimitive,
  affine: PageAffine,
  grid: boolean
): DrawPrimitive {
  const [a, b, c, d, e, f] = affine;
  const aligned = Math.abs(b) < 1e-9 && Math.abs(d) < 1e-9;
  const point = (x: number, y: number): [number, number] => [a * x + b * y + c, d * x + e * y + f];
  // Both ends of a segment, which a grid line moves along one direction only.
  const segment = (x1: number, y1: number, x2: number, y2: number): number[] => {
    if (grid && aligned && Math.abs(x1 - x2) < 0.5) return [a * x1 + c, y1, a * x2 + c, y2];
    if (grid && aligned && Math.abs(y1 - y2) < 0.5) return [x1, e * y1 + f, x2, e * y2 + f];
    return [...point(x1, y1), ...point(x2, y2)];
  };
  switch (primitive.kind) {
    case 'line': {
      const [x1, y1, x2, y2] = segment(primitive.x1, primitive.y1, primitive.x2, primitive.y2);
      return { ...primitive, x1, y1, x2, y2 };
    }
    case 'segments':
    case 'polyline':
    case 'polygon': {
      const points = blobFloats(primitive.pointsB64);
      const pairs = primitive.kind === 'segments' && grid;
      for (let i = 0; pairs && i + 3 < points.length; i += 4) {
        points.set(segment(points[i], points[i + 1], points[i + 2], points[i + 3]), i);
      }
      for (let i = 0; !pairs && i + 1 < points.length; i += 2) {
        points.set(point(points[i], points[i + 1]), i);
      }
      return { ...primitive, pointsB64: new Uint8Array(points.buffer) };
    }
    case 'points': {
      // 20 bytes per marker: x, y and radius as float32, then two colours.
      const data = blobBytes(primitive.data).slice();
      const view = new DataView(data.buffer);
      for (let i = 0; (i + 1) * 20 <= data.byteLength; i++) {
        const [x, y] = point(view.getFloat32(i * 20, true), view.getFloat32(i * 20 + 4, true));
        view.setFloat32(i * 20, x, true);
        view.setFloat32(i * 20 + 4, y, true);
      }
      return { ...primitive, data };
    }
    case 'text': {
      const [x, y] = point(primitive.x, primitive.y);
      return { ...primitive, x, y };
    }
    case 'rect':
    case 'image': {
      if (!aligned) return primitive;
      return {
        ...primitive,
        x: a * primitive.x + c,
        y: e * primitive.y + f,
        w: a * primitive.w,
        h: e * primitive.h,
      };
    }
    case 'rects': {
      if (!aligned) return primitive;
      // 16 bytes per rectangle: x, y, w and h as float32.
      const data = blobBytes(primitive.data).slice();
      const view = new DataView(data.buffer);
      for (let i = 0; (i + 1) * 16 <= data.byteLength; i++) {
        const at = i * 16;
        view.setFloat32(at, a * view.getFloat32(at, true) + c, true);
        view.setFloat32(at + 4, e * view.getFloat32(at + 4, true) + f, true);
        view.setFloat32(at + 8, a * view.getFloat32(at + 8, true), true);
        view.setFloat32(at + 12, e * view.getFloat32(at + 12, true), true);
      }
      return { ...primitive, data };
    }
    default:
      return primitive;
  }
}
//=============================================================================
