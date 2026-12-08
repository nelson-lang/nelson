//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// How a figure with GPU geometry is stacked: what the 2-D canvas draws under the 3-D
// scene, what it draws over it, and the axes lines the GPU draws in depth itself.
import type { DrawPrimitive, FigureAxesCamera, FigureWebGlMesh } from '../rpc/types';
import { multiplyMatrices, type AxesProjection } from './axesCamera';
import { AXES_PART, layoutAxesDecorations, type AxesLineSet } from './axesDecorations';
import { splitMarkerSprites, type MarkerSpriteBatch } from './figureMarkerSprites';
//=============================================================================
export interface FigureGpuLayers {
  // Drawn by the 2-D canvas below the GPU scene, then above it.
  under: DrawPrimitive[];
  over: DrawPrimitive[];
  // Grid, box and ruler lines of the 3-D axes, as line meshes tested in depth.
  decorationMeshes: FigureWebGlMesh[];
  // Depth layer of the meshes of flat axes, by mesh index: the later drawn, the nearer.
  meshLayers: Map<number, number>;
}
//=============================================================================
// Ids of the decoration meshes, clear of the indices the engine numbers its meshes with.
const DECORATION_MESH_BASE = 1_000_000;
const MESHES_PER_AXES = 16;
// Decoration lines lie on the faces of the data box: pushed back a little, so data
// drawn on such a face stays over them.
const DECORATION_DEPTH_BIAS = -0.0003;
const DEPTH_SHRINK = 1.0 - 1e-5;
const NO_TRIANGLES = new Uint16Array(0);
//=============================================================================
// Handles of the axes whose data the GPU draws, from the mesh and grid ranges of the cameras.
export function figureGpuAxes(
  cameras: FigureAxesCamera[] | undefined,
  meshCount: number,
  gridCount: number
): Set<number> {
  const axes = new Set<number>();
  if (!cameras) return axes;
  cameras.forEach((camera, index) => {
    const next = cameras[index + 1];
    const meshEnd = next ? next.meshMark : meshCount;
    const gridEnd = next ? next.gridMark : gridCount;
    if (meshEnd > camera.meshMark || gridEnd > camera.gridMark) axes.add(camera.handle);
  });
  return axes;
}
//=============================================================================
function cssColor(color: string): [number, number, number, number] {
  const match = /rgba?\(([^)]+)\)/.exec(color);
  if (!match) return [0, 0, 0, 1];
  const parts = match[1].split(',').map((value) => Number(value));
  return [
    (parts[0] ?? 0) / 255,
    (parts[1] ?? 0) / 255,
    (parts[2] ?? 0) / 255,
    Number.isFinite(parts[3]) ? parts[3] : 1,
  ];
}
//=============================================================================
// The transform a camera was painted with, in the form the decoration layout takes.
function paintedProjection(camera: FigureAxesCamera): AxesProjection {
  const depthProjection = camera.projection.slice();
  for (let column = 0; column < 4; column++) depthProjection[column * 4 + 2] *= DEPTH_SHRINK;
  const viewport = camera.viewport as [number, number, number, number];
  return {
    model: camera.model,
    projection: camera.projection,
    depthProjection,
    viewport,
    frameViewport: [
      viewport[0] - camera.offset[0],
      viewport[1] - camera.offset[1],
      viewport[2],
      viewport[3],
    ],
    cameraPosition: camera.cameraPosition as [number, number, number],
    cameraTarget: camera.cameraTarget as [number, number, number],
    cameraUpVector: camera.cameraUpVector as [number, number, number],
    cameraViewAngle: camera.cameraViewAngle,
    renderedAs2D: camera.flat === true,
  };
}
//=============================================================================
function lineSetMesh(
  set: AxesLineSet,
  camera: FigureAxesCamera,
  projection: AxesProjection,
  id: number
): FigureWebGlMesh {
  const origin = [set.data[0], set.data[1], set.data[2]];
  const positions = new Float32Array(set.data.length);
  let hash = 2166136261;
  for (let k = 0; k < set.data.length; k++) {
    positions[k] = set.data[k] - origin[k % 3];
    hash = Math.imul(hash ^ Math.round(positions[k] * 4096), 16777619);
  }
  const count = set.data.length / 3;
  const lineIndices = count <= 65535 ? new Uint16Array(count) : new Uint32Array(count);
  for (let k = 0; k < count; k++) lineIndices[k] = k;
  const translation = [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, origin[0], origin[1], origin[2], 1];
  return {
    id,
    revision: `${count}:${origin.join(',')}:${hash >>> 0}`,
    positions,
    triangleIndices: NO_TRIANGLES,
    lineIndices,
    model: multiplyMatrices(camera.model, translation),
    projection: projection.depthProjection,
    viewport: projection.viewport,
    lineColor: cssColor(set.color),
    lineWidth: Math.max(1.0, set.width),
    lineDash: set.dash,
    lineDepthBias: DECORATION_DEPTH_BIAS,
    drawFaces: false,
  } as FigureWebGlMesh;
}
//=============================================================================
function overlapsAxesViewport(
  rect: Extract<DrawPrimitive, { kind: 'rect' }>,
  camera: FigureAxesCamera
): boolean {
  const [x, bottom, width, height] = camera.viewport;
  const top = camera.offset[2] + camera.frame[1] + camera.offset[1] - bottom - height;
  return (
    x < rect.x + rect.w && x + width > rect.x && top < rect.y + rect.h && top + height > rect.y
  );
}
//=============================================================================
// Axis lines and ticks of a flat axes painted before its GPU data (Layer 'bottom') lie
// under the scene.
function beforeFlatScene(flatStart: Map<number, number>, primitive: DrawPrimitive): boolean {
  const start = flatStart.get(primitive.axes ?? 0);
  return (
    start !== undefined &&
    (primitive.part ?? 0) <= AXES_PART.ticksZ &&
    (primitive.after ?? 0) <= start
  );
}
//=============================================================================
// Splits the display list around the GPU scene. A 3-D axes whose data the GPU draws has
// its grid, box and ruler lines drawn by the GPU too; everything painted after the data
// of such an axes (ticks, labels, legends, colorbars) goes over the scene.
export function composeFigureGpuLayers(
  primitives: DrawPrimitive[],
  cameras: FigureAxesCamera[] | undefined,
  gpuAxes: Set<number>,
  meshCount = 0
): FigureGpuLayers {
  const under: DrawPrimitive[] = [];
  const over: DrawPrimitive[] = [];
  const decorationMeshes: FigureWebGlMesh[] = [];
  // A flat axes has no depth: the order of drawing decides what covers what. Its meshes
  // are layered in that order, and its flat data drawn after a mesh is painted over them.
  const meshLayers = new Map<number, number>();
  const flatStart = new Map<number, number>();
  (cameras ?? []).forEach((camera, index) => {
    if (!gpuAxes.has(camera.handle) || camera.flat === false) return;
    flatStart.set(camera.handle, camera.meshMark + camera.gridMark);
    const end = cameras?.[index + 1]?.meshMark ?? meshCount;
    for (let mesh = camera.meshMark; mesh < end; mesh++) meshLayers.set(mesh, end - 1 - mesh);
  });
  // Axes whose lines the GPU draws: their flat grid and line primitives are dropped.
  const drawnInDepth = new Set<number>();
  (cameras ?? []).forEach((camera, index) => {
    if (!gpuAxes.has(camera.handle) || camera.flat !== false || !camera.decorations) return;
    const projection = paintedProjection(camera);
    const layout = layoutAxesDecorations(camera, projection, camera.view[0], camera.view[1]);
    if (!layout) return;
    drawnInDepth.add(camera.handle);
    layout.lineSets.slice(0, MESHES_PER_AXES).forEach((set, k) => {
      decorationMeshes.push(
        lineSetMesh(set, camera, projection, DECORATION_MESH_BASE + index * MESHES_PER_AXES + k)
      );
    });
  });
  const cameraByHandle = new Map(cameras?.map((camera) => [camera.handle, camera]));
  const coveredAxes = new Set<number>();
  const dataPainted = new Set<number>();
  for (const primitive of primitives) {
    if (primitive.kind.startsWith('clip')) {
      under.push(primitive);
      over.push(primitive);
      continue;
    }
    const axes = primitive.axes ?? 0;
    const part = primitive.part ?? 0;
    if (!gpuAxes.has(axes)) {
      // A panel background outside earlier GPU axes belongs below the GPU layer,
      // so it does not cover the meshes of its own axes drawn later.
      const coversScene =
        coveredAxes.size > 0 &&
        (primitive.kind !== 'rect' ||
          !primitive.fill ||
          [...coveredAxes].some((handle) => {
            const camera = cameraByHandle.get(handle);
            return !camera || overlapsAxesViewport(primitive, camera);
          }));
      (coversScene ? over : under).push(primitive);
      continue;
    }
    if (part === AXES_PART.children) {
      coveredAxes.add(axes);
      dataPainted.add(axes);
      const start = flatStart.get(axes);
      (start !== undefined && (primitive.after ?? 0) > start ? over : under).push(primitive);
    } else if (part === AXES_PART.background) {
      under.push(primitive);
    } else if (
      drawnInDepth.has(axes) &&
      (part === AXES_PART.grid || part === AXES_PART.lines) &&
      primitive.kind === 'segments'
    ) {
      // Drawn by the GPU, in depth.
    } else if (
      dataPainted.has(axes) ||
      part >= AXES_PART.labelX ||
      (part >= AXES_PART.lines && !beforeFlatScene(flatStart, primitive))
    ) {
      coveredAxes.add(axes);
      over.push(primitive);
    } else {
      under.push(primitive);
    }
  }
  return { under, over, decorationMeshes, meshLayers };
}
//=============================================================================
// Ids of the meshes made from flat strokes, clear of the other ranges.
const DEPTH_LINE_MESH_BASE = 2_000_000;
const IDENTITY = [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1];
//=============================================================================
const blobFloats = (blob: string | Uint8Array): Float32Array => {
  let bytes: Uint8Array;
  if (typeof blob === 'string') {
    const decoded = atob(blob);
    bytes = new Uint8Array(decoded.length);
    for (let i = 0; i < decoded.length; i++) bytes[i] = decoded.charCodeAt(i);
  } else {
    bytes = blob;
  }
  return new Float32Array(bytes.slice(0, bytes.byteLength - (bytes.byteLength % 4)).buffer);
};
//=============================================================================
// Takes the strokes of 3-D axes that carry the depth of their points (stems, arrows,
// outlines) out of the flat list and returns them as line meshes in screen space: the
// GPU then tests them in depth against the surfaces. `height` is the figure height.
export function splitDepthLines(
  primitives: DrawPrimitive[],
  width: number,
  height: number
): { flat: DrawPrimitive[]; meshes: FigureWebGlMesh[] } {
  const flat: DrawPrimitive[] = [];
  const meshes: FigureWebGlMesh[] = [];
  type Clip = [number, number, number, number];
  const whole: Clip = [0, 0, width, height];
  let clip: Clip = whole;
  const stack: Clip[] = [];
  // Strokes drawn one after the other with the same look and clip share a mesh.
  let run: { key: string; clip: Clip; points: number[]; primitive: DrawPrimitive } | null = null;
  const flush = () => {
    if (!run || run.points.length < 6) {
      run = null;
      return;
    }
    const { points, primitive } = run;
    const [cx, cy, cw, ch] = run.clip;
    const style = primitive as { stroke?: string; width?: number; dash?: number[] };
    const positions = new Float32Array(points);
    let hash = 2166136261;
    for (let k = 0; k < positions.length; k++) {
      hash = Math.imul(hash ^ Math.round(positions[k] * 64), 16777619);
    }
    const count = positions.length / 3;
    const lineIndices = count <= 65535 ? new Uint16Array(count) : new Uint32Array(count);
    for (let k = 0; k < count; k++) lineIndices[k] = k;
    // Page pixels of the clip rectangle to clip space; the depth goes through.
    const projection = [
      2 / cw,
      0,
      0,
      0,
      0,
      -2 / ch,
      0,
      0,
      0,
      0,
      DEPTH_SHRINK,
      0,
      -1 - (2 * cx) / cw,
      1 + (2 * cy) / ch,
      0,
      1,
    ];
    meshes.push({
      id: DEPTH_LINE_MESH_BASE + meshes.length,
      revision: `${count}:${hash >>> 0}`,
      positions,
      triangleIndices: NO_TRIANGLES,
      lineIndices,
      model: IDENTITY,
      projection,
      viewport: [cx, height - cy - ch, cw, ch],
      lineColor: cssColor(style.stroke ?? 'rgba(0,0,0,1)'),
      lineWidth: style.width ?? 1,
      lineDash: style.dash,
      drawFaces: false,
    } as FigureWebGlMesh);
    run = null;
  };
  for (const primitive of primitives) {
    if (primitive.kind === 'clipSave') stack.push(clip);
    else if (primitive.kind === 'clipRestore') clip = stack.pop() ?? whole;
    else if (primitive.kind === 'clip') clip = [primitive.x, primitive.y, primitive.w, primitive.h];
    const segments: number[] = [];
    if (primitive.kind === 'line' && primitive.depths && primitive.depths.length >= 2) {
      segments.push(primitive.x1, primitive.y1, primitive.depths[0]);
      segments.push(primitive.x2, primitive.y2, primitive.depths[1]);
    } else if (
      (primitive.kind === 'polyline' || primitive.kind === 'segments') &&
      primitive.depthsB64
    ) {
      const points = blobFloats(primitive.pointsB64);
      const depths = blobFloats(primitive.depthsB64);
      const step = primitive.kind === 'segments' ? 2 : 1;
      for (let k = 0; k + 1 < depths.length; k += step) {
        segments.push(points[2 * k], points[2 * k + 1], depths[k]);
        segments.push(points[2 * k + 2], points[2 * k + 3], depths[k + 1]);
      }
    }
    // A point behind the camera has no depth to test: such a stroke stays flat.
    if (segments.length < 6 || segments.some((value, k) => k % 3 === 2 && value > 1.5)) {
      if (!primitive.kind.startsWith('clip') || clip[2] <= 0 || clip[3] <= 0) flush();
      flat.push(primitive);
      continue;
    }
    const style = primitive as { stroke?: string; width?: number; dash?: number[] };
    const key = `${style.stroke}|${style.width}|${(style.dash ?? []).join(',')}|${clip.join(',')}`;
    if (!run || run.key !== key) {
      flush();
      run = { key, clip, points: [], primitive };
    }
    for (const value of segments) run.points.push(value);
  }
  flush();
  return { flat, meshes };
}
//=============================================================================
// What the flat canvas draws under and over the scene; null when the GPU draws no axes.
export function figureGpuLayers(
  primitives: DrawPrimitive[],
  axesCameras: FigureAxesCamera[] | undefined,
  meshCount: number,
  gridCount: number
): FigureGpuLayers | null {
  const gpuAxes = figureGpuAxes(axesCameras, meshCount, gridCount);
  return gpuAxes.size > 0
    ? composeFigureGpuLayers(primitives, axesCameras, gpuAxes, meshCount)
    : null;
}
//=============================================================================
// Takes out of the flat list what carries its depth: markers and strokes join the scene.
export function figureDepthParts(
  under: DrawPrimitive[],
  width: number,
  height: number
): { flat: DrawPrimitive[]; markers: MarkerSpriteBatch[]; meshes: FigureWebGlMesh[] } {
  const sprites = splitMarkerSprites(under);
  const lines = splitDepthLines(sprites.flat, width, height);
  return { flat: lines.flat, markers: sprites.batches, meshes: lines.meshes };
}
//=============================================================================
// The meshes of the scene in drawing order: the axes lines first, the data over them.
export function figureSceneMeshes(
  layers: FigureGpuLayers | null,
  webglMeshes: FigureWebGlMesh[],
  depthLineMeshes: FigureWebGlMesh[]
): FigureWebGlMesh[] {
  const layered = layers?.meshLayers.size
    ? webglMeshes.map((mesh, index) => {
        const depthLayer = layers.meshLayers.get(index);
        return depthLayer ? { ...mesh, depthLayer } : mesh;
      })
    : webglMeshes;
  return layers?.decorationMeshes.length || depthLineMeshes.length
    ? [...(layers?.decorationMeshes ?? []), ...layered, ...depthLineMeshes]
    : layered;
}
//=============================================================================
export interface FigureScenePlan {
  // Drawn by the flat canvas under the scene.
  flat: DrawPrimitive[];
  markers: MarkerSpriteBatch[];
  sceneMeshes: FigureWebGlMesh[];
  // Drawn by the flat canvas after the scene.
  over: DrawPrimitive[];
}
//=============================================================================
// How one frame is shared between the flat canvas and the GPU scene.
export function planFigureScene(
  primitives: DrawPrimitive[],
  webglMeshes: FigureWebGlMesh[],
  surfaceGrids: { length: number },
  axesCameras: FigureAxesCamera[] | undefined,
  width: number,
  height: number,
  gpuScene: boolean
): FigureScenePlan {
  if (!gpuScene) return { flat: primitives, markers: [], sceneMeshes: webglMeshes, over: [] };
  const layers = figureGpuLayers(primitives, axesCameras, webglMeshes.length, surfaceGrids.length);
  const parts = figureDepthParts(layers?.under ?? primitives, width, height);
  return {
    flat: parts.flat,
    markers: parts.markers,
    sceneMeshes: figureSceneMeshes(layers, webglMeshes, parts.meshes),
    over: layers?.over ?? [],
  };
}
//=============================================================================
