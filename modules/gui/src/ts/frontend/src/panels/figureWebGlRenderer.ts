//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { FigureSurfaceGrid, FigureWebGlMesh } from '../rpc/types';
import {
  DepthPeeler,
  PEEL_DEPTH_UNIT,
  PEEL_FIRST,
  PEEL_FRAGMENT_GLSL,
  PEEL_NEXT,
  PEEL_OFF,
  PEEL_OPAQUE_UNIT,
  boxPixelRect,
  seeThroughDraw,
  unionRect,
  type PixelRect,
} from './figureDepthPeel';
import { MarkerSpritePainter, type MarkerSpriteBatch } from './figureMarkerSprites';
import { SurfaceGridPainter } from './figureSurfaceGridRenderer';
import {
  boxDepthRange,
  depthGroups,
  gridTrianglePiece,
  meshTriangleKeys,
  orderPieces,
  type DepthRange,
  type GridPiece,
  type OrderedRun,
  type SortablePiece,
} from './figureTranslucentOrder';
//=============================================================================
export type FigureWebGlBackend = 'webgl2';
export type FigureWebGlCanvasSource = HTMLCanvasElement | OffscreenCanvas;
export interface FigureWebGlRenderer {
  readonly backend: FigureWebGlBackend;
  render(
    meshes: FigureWebGlMesh[],
    width: number,
    height: number,
    dpr: number,
    flush?: boolean,
    grids?: FigureSurfaceGrid[],
    markers?: MarkerSpriteBatch[]
  ): void;
  destroy(): void;
}
//=============================================================================
export function expandLineSegmentEndpoints(
  positions: ArrayLike<number>,
  indices: ArrayLike<number>
): Float32Array<ArrayBuffer> {
  const out = new Float32Array((indices.length / 2) * 6);
  let target = 0;
  for (let index = 0; index + 1 < indices.length; index += 2) {
    const start = indices[index] * 3;
    const end = indices[index + 1] * 3;
    out[target++] = positions[start];
    out[target++] = positions[start + 1];
    out[target++] = positions[start + 2];
    out[target++] = positions[end];
    out[target++] = positions[end + 1];
    out[target++] = positions[end + 2];
  }
  return out;
}
//=============================================================================
// Per-segment start/end colours for the line pass, picked from per-vertex colours
// by the same index pairs the endpoints use: [sR,sG,sB,sA, eR,eG,eB,eA] per segment.
export function expandLineSegmentColors(
  colors: ArrayLike<number>,
  indices: ArrayLike<number>
): Float32Array<ArrayBuffer> {
  const out = new Float32Array((indices.length / 2) * 8);
  // Byte colours are 0..255; the line program expects 0..1.
  const scale = colors instanceof Uint8Array ? 1 / 255 : 1;
  let target = 0;
  for (let index = 0; index + 1 < indices.length; index += 2) {
    const start = indices[index] * 4;
    const end = indices[index + 1] * 4;
    out[target++] = colors[start] * scale;
    out[target++] = colors[start + 1] * scale;
    out[target++] = colors[start + 2] * scale;
    out[target++] = colors[start + 3] * scale;
    out[target++] = colors[end] * scale;
    out[target++] = colors[end + 1] * scale;
    out[target++] = colors[end + 2] * scale;
    out[target++] = colors[end + 3] * scale;
  }
  return out;
}
//=============================================================================
// Distance in device pixels from the start of its polyline to the start of each line
// segment, so a dash pattern runs unbroken along a curve under the current view.
export function lineSegmentStartDistances(
  positions: ArrayLike<number>,
  indices: ArrayLike<number>,
  model: ArrayLike<number>,
  projection: ArrayLike<number>,
  widthPixels: number,
  heightPixels: number
): Float32Array<ArrayBuffer> {
  const out = new Float32Array(indices.length / 2);
  const matrix = new Float64Array(16);
  for (let col = 0; col < 4; col++) {
    for (let row = 0; row < 4; row++) {
      let sum = 0;
      for (let k = 0; k < 4; k++) sum += projection[k * 4 + row] * model[col * 4 + k];
      matrix[col * 4 + row] = sum;
    }
  }
  const pixel = (vertex: number): [number, number] => {
    const x = positions[vertex * 3];
    const y = positions[vertex * 3 + 1];
    const z = positions[vertex * 3 + 2];
    const w = matrix[3] * x + matrix[7] * y + matrix[11] * z + matrix[15] || 1;
    return [
      ((matrix[0] * x + matrix[4] * y + matrix[8] * z + matrix[12]) / w) * widthPixels * 0.5,
      ((matrix[1] * x + matrix[5] * y + matrix[9] * z + matrix[13]) / w) * heightPixels * 0.5,
    ];
  };
  let previousEnd = -1;
  let distance = 0;
  for (let segment = 0; segment * 2 + 1 < indices.length; segment++) {
    const start = indices[segment * 2];
    const end = indices[segment * 2 + 1];
    // A segment that does not continue the previous one starts a new polyline. The meshes
    // repeat the shared vertex, so the ends are compared by position, not by index.
    if (!sameVertex(positions, start, previousEnd)) distance = 0;
    out[segment] = distance;
    const a = pixel(start);
    const b = pixel(end);
    distance += Math.hypot(b[0] - a[0], b[1] - a[1]);
    previousEnd = end;
  }
  return out;
}
//=============================================================================
function sameVertex(positions: ArrayLike<number>, a: number, b: number): boolean {
  if (a === b) return true;
  if (a < 0 || b < 0) return false;
  return (
    positions[a * 3] === positions[b * 3] &&
    positions[a * 3 + 1] === positions[b * 3 + 1] &&
    positions[a * 3 + 2] === positions[b * 3 + 2]
  );
}
//=============================================================================
export function needsDepthPrepass(meshes: Pick<FigureWebGlMesh, 'drawFaces'>[]): boolean {
  return meshes.some((mesh) => !mesh.drawFaces);
}
//=============================================================================
const LINE_SEGMENT_CORNERS = new Float32Array([0, -1, 1, -1, 0, 1, 0, 1, 1, -1, 1, 1]);
const SOLID_LINE = [0, 0, 0, 0];
const NO_CLIP_LOWER = [-1e30, -1e30, -1e30, 0];
const NO_CLIP_UPPER = [1e30, 1e30, 1e30, 0];
// Index of each program in the clip uniform table.
const CLIP_DEPTH = 0;
const CLIP_FILL = 1;
const CLIP_LINE = 2;
const CLIP_LINE_VC = 3;
// Lines sit a hair nearer than the faces they run along.
const LINE_DEPTH_BIAS = 0.00002;
// Depth between two meshes of a flat axes drawn one after the other: more than the
// bias of a line, so a later mesh covers the faces and the edges of an earlier one.
const DEPTH_LAYER_STEP = 0.0001;
const MAX_DEPTH_LAYERS = 4000;
//=============================================================================
// The projection of a mesh, pushed back by its depth layer.
function layeredProjection(mesh: FigureWebGlMesh): Float32List {
  if (!mesh.depthLayer) return mesh.projection;
  const bias = Math.min(mesh.depthLayer, MAX_DEPTH_LAYERS) * DEPTH_LAYER_STEP;
  const projection = Float32Array.from(mesh.projection);
  for (let column = 0; column < 4; column++) {
    projection[column * 4 + 2] += bias * projection[column * 4 + 3];
  }
  return projection;
}
type CachedWebGlMesh = {
  revision: string;
  depthVao: WebGLVertexArrayObject;
  fillVao?: WebGLVertexArrayObject;
  lineVao: WebGLVertexArrayObject;
  // A second line VAO that also feeds per-vertex start/end colours, built only for
  // meshes that ask for coloured lines (colormap wireframe). The uniform line path
  // above is untouched.
  lineVcVao?: WebGLVertexArrayObject;
  vertices: WebGLBuffer;
  colors?: WebGLBuffer;
  lineColors?: WebGLBuffer;
  triangles: WebGLBuffer;
  lineEndpoints: WebGLBuffer;
  lineCorners: WebGLBuffer;
  triangleIndexType: number;
  triangleCount: number;
  lineSegmentCount: number;
  lineVertexColors: boolean;
  // Faces that let what is behind show through, and what orders them: the centre of the
  // mesh, whether its triangles wind outwards, its box and the centre of each triangle.
  translucent: boolean;
  center: [number, number, number];
  outward: boolean;
  box: number[];
  byteColors: boolean;
  orderKeys?: Float32Array;
  orderElements?: Uint32Array;
  // Faces drawn in the order of another buffer, when sorted with other objects.
  orderVao?: WebGLVertexArrayObject;
  orderBuffer?: WebGLBuffer;
  // Kept for a dashed mesh: its start distances follow the view.
  positions?: Float32Array;
  lineIndices?: ArrayLike<number>;
  lineDashVao?: WebGLVertexArrayObject;
  lineDistances?: WebGLBuffer;
};
//=============================================================================
// Faces drawn after the opaque scene: a mesh with its buffers, or a surface grid.
type SeeThroughFaces = {
  mesh?: FigureWebGlMesh;
  resource?: CachedWebGlMesh;
  grid?: FigureSurfaceGrid;
  range: DepthRange;
  outward: boolean;
  // Box of the vertices, [xmin, xmax, ymin, ymax, zmin, zmax], when known.
  box?: ArrayLike<number>;
};
// What hides see-through faces: the meshes of the frame, whose opaque faces, depth-only
// faces and lines count, and the surface grids drawn opaque.
type OpaqueScene = { meshes: FigureWebGlMesh[]; grids: FigureSurfaceGrid[] };
// Names a group of see-through objects by their data, so its state outlives one frame.
function seeThroughKey(items: SeeThroughFaces[]): string {
  return items
    .map((item) =>
      item.grid
        ? `g${item.grid.id}:${item.grid.x.revision}:${item.grid.y.revision}:${item.grid.z.revision}`
        : `m${item.mesh?.id}:${item.resource?.revision}`
    )
    .join('|');
}
//=============================================================================
// Centre of a triangle mesh and whether its triangles wind outwards from it (the sign
// of the volume they enclose), which tells the far side of a closed shape from the near one.
export function meshShape(
  positions: ArrayLike<number>,
  triangles: ArrayLike<number>
): { center: [number, number, number]; outward: boolean } {
  const count = Math.floor(positions.length / 3);
  const center: [number, number, number] = [0, 0, 0];
  for (let k = 0; k < count; k++) {
    center[0] += positions[k * 3];
    center[1] += positions[k * 3 + 1];
    center[2] += positions[k * 3 + 2];
  }
  if (count > 0) {
    center[0] /= count;
    center[1] /= count;
    center[2] /= count;
  }
  let volume = 0;
  for (let k = 0; k + 2 < triangles.length; k += 3) {
    const a = triangles[k] * 3;
    const b = triangles[k + 1] * 3;
    const c = triangles[k + 2] * 3;
    const ax = positions[a] - center[0];
    const ay = positions[a + 1] - center[1];
    const az = positions[a + 2] - center[2];
    const bx = positions[b] - center[0];
    const by = positions[b + 1] - center[1];
    const bz = positions[b + 2] - center[2];
    const cx = positions[c] - center[0];
    const cy = positions[c + 1] - center[1];
    const cz = positions[c + 2] - center[2];
    volume += ax * (by * cz - bz * cy) - ay * (bx * cz - bz * cx) + az * (bx * cy - by * cx);
  }
  return { center, outward: volume >= 0 };
}
//=============================================================================
const gridShapes = new WeakMap<object, { center: [number, number, number]; outward: boolean }>();
const gridPieces = new WeakMap<object, { x: object; y: object; piece: GridPiece }>();
// Triangles of a surface grid with their ordering points, kept while its arrays stay.
function gridPiece(grid: FigureSurfaceGrid): GridPiece | null {
  const x = grid.x.values;
  const y = grid.y.values;
  const z = grid.z.values;
  if (!x || !y || !z) return null;
  const known = gridPieces.get(z);
  if (known && known.x === x && known.y === y) return known.piece;
  const piece = gridTrianglePiece(grid.rows, grid.cols, grid.x, grid.y, grid.z);
  gridPieces.set(z, { x, y, piece });
  return piece;
}
// The same for a surface grid, from a coarse sample of its vertices.
function gridShape(grid: FigureSurfaceGrid): {
  center: [number, number, number];
  outward: boolean;
} {
  const fallback = { center: [0, 0, 0] as [number, number, number], outward: true };
  const z = grid.z?.values;
  if (!z || !(z instanceof Float32Array)) return fallback;
  const known = gridShapes.get(z);
  if (known) return known;
  const value = (channel: FigureSurfaceGrid['x'], row: number, col: number): number => {
    const values = channel.values;
    if (!values || typeof values === 'string') return 0;
    const width = channel.width || 1;
    const height = channel.height || 1;
    return values[Math.min(row, height - 1) * width + Math.min(col, width - 1)] ?? 0;
  };
  const rowStep = Math.max(1, Math.floor(grid.rows / 24));
  const colStep = Math.max(1, Math.floor(grid.cols / 24));
  const positions: number[] = [];
  const triangles: number[] = [];
  const rows: number[] = [];
  const cols: number[] = [];
  for (let row = 0; row < grid.rows; row += rowStep) rows.push(row);
  for (let col = 0; col < grid.cols; col += colStep) cols.push(col);
  for (const row of rows) {
    for (const col of cols) {
      positions.push(value(grid.x, row, col), value(grid.y, row, col), value(grid.z, row, col));
    }
  }
  for (let r = 0; r + 1 < rows.length; r++) {
    for (let c = 0; c + 1 < cols.length; c++) {
      const v00 = r * cols.length + c;
      const v10 = v00 + cols.length;
      // Same cut and winding as the grid faces: (v00, v10, v01) and (v10, v11, v01).
      triangles.push(v00, v10, v00 + 1, v10, v10 + 1, v00 + 1);
    }
  }
  const shape = meshShape(positions, triangles);
  gridShapes.set(z, shape);
  return shape;
}
//=============================================================================
const compileShader = (gl: WebGL2RenderingContext, type: number, source: string): WebGLShader => {
  const shader = gl.createShader(type);
  if (!shader) throw new Error('Cannot allocate WebGL shader');
  gl.shaderSource(shader, source);
  gl.compileShader(shader);
  if (!gl.getShaderParameter(shader, gl.COMPILE_STATUS)) {
    const message = gl.getShaderInfoLog(shader) ?? 'WebGL shader compilation failed';
    gl.deleteShader(shader);
    throw new Error(message);
  }
  return shader;
};
//=============================================================================
const linkProgram = (
  gl: WebGL2RenderingContext,
  vertexSource: string,
  fragmentSource: string
): WebGLProgram => {
  const vertex = compileShader(gl, gl.VERTEX_SHADER, vertexSource);
  const fragment = compileShader(gl, gl.FRAGMENT_SHADER, fragmentSource);
  const program = gl.createProgram();
  if (!program) throw new Error('Cannot allocate WebGL program');
  gl.attachShader(program, vertex);
  gl.attachShader(program, fragment);
  gl.linkProgram(program);
  gl.deleteShader(vertex);
  gl.deleteShader(fragment);
  if (!gl.getProgramParameter(program, gl.LINK_STATUS)) {
    throw new Error(gl.getProgramInfoLog(program) ?? 'WebGL program link failed');
  }
  return program;
};
//=============================================================================
const uniformLocation = (
  gl: WebGL2RenderingContext,
  program: WebGLProgram,
  name: string
): WebGLUniformLocation => {
  const location = gl.getUniformLocation(program, name);
  if (location === null) throw new Error(`WebGL uniform ${name} unavailable`);
  return location;
};
//=============================================================================
class WebGl2Renderer implements FigureWebGlRenderer {
  readonly backend = 'webgl2' as const;
  private readonly gl: WebGL2RenderingContext;
  private readonly depthProgram: WebGLProgram;
  private readonly fillProgram: WebGLProgram;
  private readonly lineProgram: WebGLProgram;
  private readonly depthModelLocation: WebGLUniformLocation;
  private readonly depthProjectionLocation: WebGLUniformLocation;
  private readonly fillModelLocation: WebGLUniformLocation;
  private readonly fillProjectionLocation: WebGLUniformLocation;
  private readonly fillPeelLocations: WebGLUniformLocation[];
  private readonly lineModelLocation: WebGLUniformLocation;
  private readonly lineProjectionLocation: WebGLUniformLocation;
  private readonly lineColorLocation: WebGLUniformLocation;
  private readonly lineViewportLocation: WebGLUniformLocation;
  private readonly lineWidthLocation: WebGLUniformLocation;
  private readonly lineDashLocation: WebGLUniformLocation;
  private readonly lineDepthBiasLocation: WebGLUniformLocation;
  // A sibling of lineProgram that reads per-vertex start/end colours instead of a
  // uniform lineColor (colormap wireframe). Same geometry/attributes otherwise.
  private readonly lineVcProgram: WebGLProgram;
  private readonly lineVcModelLocation: WebGLUniformLocation;
  private readonly lineVcProjectionLocation: WebGLUniformLocation;
  private readonly lineVcViewportLocation: WebGLUniformLocation;
  private readonly lineVcWidthLocation: WebGLUniformLocation;
  // Clip box of each program: lower then upper corner.
  private readonly clipLocations: [WebGLUniformLocation, WebGLUniformLocation][];
  private readonly meshes = new Map<number, CachedWebGlMesh>();
  private readonly activeMeshIds = new Set<number>();
  private readonly renderResources: CachedWebGlMesh[] = [];
  // Created with the first surface grid, so a figure without one compiles no extra shader.
  private gridPainter: SurfaceGridPainter | null = null;
  // Created with the first marker batch.
  private markerPainter: MarkerSpritePainter | null = null;
  // Face order of each group of see-through objects sorted together, with the view it
  // was sorted for.
  private readonly faceOrders = new Map<string, { view: string; runs: OrderedRun[] }>();
  // Peels see-through objects that cross; created with the first such group, null when
  // the context cannot peel.
  private peeler: DepthPeeler | null | undefined = undefined;
  // Samples per pixel side of the target the faces are drawn into, which scales viewports.
  private viewportScale = 1;
  constructor(private readonly canvas: FigureWebGlCanvasSource) {
    const gl = canvas.getContext('webgl2', {
      alpha: true,
      antialias: true,
      premultipliedAlpha: true,
      preserveDrawingBuffer: false,
      // Marks the samples covered by peeled see-through objects.
      stencil: true,
    }) as WebGL2RenderingContext | null;
    if (!gl) throw new Error('WebGL2 unavailable');
    this.gl = gl;
    this.depthProgram = linkProgram(
      gl,
      `#version 300 es
       layout(location=0) in vec3 position;
       uniform mat4 model;
       uniform mat4 projection;
       // Sampled inside the face: at a corner of a multisampled pixel the centre can lie
       // outside it, and a position pushed past the clip box would drop a covered sample.
       centroid out vec3 dataPosition;
       void main() {
         gl_Position = projection * model * vec4(position, 1.0);
         dataPosition = position;
       }`,
      `#version 300 es
       precision highp float;
       uniform vec4 clipMin;
       uniform vec4 clipMax;
       centroid in vec3 dataPosition;
       out vec4 color;
       void main() {
         if (any(lessThan(dataPosition, clipMin.xyz)) ||
             any(greaterThan(dataPosition, clipMax.xyz))) discard;
         color = vec4(0.0);
       }`
    );
    this.fillProgram = linkProgram(
      gl,
      `#version 300 es
       layout(location=0) in vec3 position;
       layout(location=1) in vec4 vertexColor;
       uniform mat4 model;
       uniform mat4 projection;
       out vec4 fillColor;
       centroid out vec3 dataPosition;
       void main() {
         gl_Position = projection * model * vec4(position, 1.0);
         fillColor = vertexColor;
         dataPosition = position;
       }`,
      `#version 300 es
       precision highp float;
       in vec4 fillColor;
       centroid in vec3 dataPosition;
       uniform vec4 clipMin;
       uniform vec4 clipMax;
       ${PEEL_FRAGMENT_GLSL}
       out vec4 color;
       void main() {
         if (any(lessThan(dataPosition, clipMin.xyz)) ||
             any(greaterThan(dataPosition, clipMax.xyz))) discard;
         peelTest();
         color = fillColor;
       }`
    );
    this.lineProgram = linkProgram(
      gl,
      `#version 300 es
       layout(location=0) in vec3 startPosition;
       layout(location=1) in vec3 endPosition;
       layout(location=2) in vec2 corner;
       layout(location=3) in float startDistance;
       uniform mat4 model;
       uniform mat4 projection;
       uniform vec2 viewportSize;
       uniform float lineWidth;
       uniform float depthBias;
       // Pixels from the start of the segment: along it, then across it.
       out vec2 offset;
       flat out float segmentLength;
       flat out float segmentStart;
       out vec3 dataPosition;
       void main() {
         vec4 startClip = projection * model * vec4(startPosition, 1.0);
         vec4 endClip = projection * model * vec4(endPosition, 1.0);
         bool atEnd = corner.x > 0.5;
         vec4 clip = atEnd ? endClip : startClip;
         vec2 deltaPixels = (endClip.xy / endClip.w - startClip.xy / startClip.w)
           * viewportSize * 0.5;
         float lengthPixels = max(length(deltaPixels), 0.0001);
         vec2 direction = deltaPixels / lengthPixels;
         vec2 normalPixels = vec2(-direction.y, direction.x);
         // A line is at least one pixel wide, as on the 2-D canvas.
         float halfWidth = max(lineWidth, 1.0) * 0.5;
         float extent = halfWidth + 0.5;
         // A wide line is rounded past both ends, so consecutive segments join without
         // a notch; a hairline keeps its square ends.
         float cap = halfWidth > 0.9 ? extent : 0.0;
         float capSide = atEnd ? cap : -cap;
         clip.xy += (normalPixels * corner.y * extent + direction * capSide)
           * 2.0 / viewportSize * clip.w;
         clip.z -= depthBias * clip.w;
         gl_Position = clip;
         offset = vec2(corner.x * lengthPixels + capSide, corner.y * extent);
         segmentLength = lengthPixels;
         segmentStart = startDistance;
         dataPosition = atEnd ? endPosition : startPosition;
       }`,
      `#version 300 es
       precision highp float;
       uniform vec4 lineColor;
       uniform float lineWidth;
       // Dash lengths in device pixels (on, off, on, off); all zero for a solid line.
       uniform vec4 dash;
       uniform vec4 clipMin;
       uniform vec4 clipMax;
       in vec2 offset;
       flat in float segmentLength;
       flat in float segmentStart;
       in vec3 dataPosition;
       out vec4 color;
       void main() {
         if (any(lessThan(dataPosition, clipMin.xyz)) ||
             any(greaterThan(dataPosition, clipMax.xyz))) discard;
         float inside = clamp(offset.x, 0.0, segmentLength);
         float period = dash.x + dash.y + dash.z + dash.w;
         if (period > 0.0) {
           float t = mod(segmentStart + inside, period);
           bool on = t < dash.x || (t >= dash.x + dash.y && t < dash.x + dash.y + dash.z);
           if (!on) discard;
         }
         // Distance to the segment: its ends are half discs.
         float halfWidth = max(lineWidth, 1.0) * 0.5;
         float distance = length(vec2(offset.x - inside, offset.y));
         // One pixel of ramp centred on the edge: the area covered is the line width.
         float coverage = clamp(halfWidth + 0.5 - distance, 0.0, 1.0);
         if (coverage <= 0.0) discard;
         color = vec4(lineColor.rgb, lineColor.a * coverage);
       }`
    );
    // Same line geometry, but the colour is interpolated from per-vertex start/end
    // colours (picked by corner.x), for a colormap-coloured wireframe.
    this.lineVcProgram = linkProgram(
      gl,
      `#version 300 es
       layout(location=0) in vec3 startPosition;
       layout(location=1) in vec3 endPosition;
       layout(location=2) in vec2 corner;
       layout(location=3) in vec4 startColor;
       layout(location=4) in vec4 endColor;
       uniform mat4 model;
       uniform mat4 projection;
       uniform vec2 viewportSize;
       uniform float lineWidth;
       out float edge;
       out vec4 segColor;
       out vec3 dataPosition;
       void main() {
         vec4 startClip = projection * model * vec4(startPosition, 1.0);
         vec4 endClip = projection * model * vec4(endPosition, 1.0);
         bool atEnd = corner.x > 0.5;
         vec4 clip = atEnd ? endClip : startClip;
         vec2 deltaPixels = (endClip.xy / endClip.w - startClip.xy / startClip.w)
           * viewportSize * 0.5;
         float lengthPixels = max(length(deltaPixels), 0.0001);
         vec2 normalPixels = vec2(-deltaPixels.y, deltaPixels.x) / lengthPixels;
         float halfWidth = max(lineWidth, 1.0) * 0.5;
         float extent = halfWidth + 0.5;
         clip.xy += normalPixels * corner.y * extent * 2.0 / viewportSize * clip.w;
         clip.z -= 0.00002 * clip.w;
         gl_Position = clip;
         edge = corner.y * extent;
         segColor = atEnd ? endColor : startColor;
         dataPosition = atEnd ? endPosition : startPosition;
       }`,
      `#version 300 es
       precision highp float;
       uniform float lineWidth;
       uniform vec4 clipMin;
       uniform vec4 clipMax;
       in float edge;
       in vec4 segColor;
       in vec3 dataPosition;
       out vec4 color;
       void main() {
         if (any(lessThan(dataPosition, clipMin.xyz)) ||
             any(greaterThan(dataPosition, clipMax.xyz))) discard;
         float halfWidth = max(lineWidth, 1.0) * 0.5;
         float coverage = clamp(halfWidth + 0.5 - abs(edge), 0.0, 1.0);
         color = vec4(segColor.rgb, segColor.a * coverage);
       }`
    );
    this.depthModelLocation = uniformLocation(gl, this.depthProgram, 'model');
    this.depthProjectionLocation = uniformLocation(gl, this.depthProgram, 'projection');
    this.fillModelLocation = uniformLocation(gl, this.fillProgram, 'model');
    this.fillProjectionLocation = uniformLocation(gl, this.fillProgram, 'projection');
    this.fillPeelLocations = ['peelMode', 'peelDepth', 'peelOpaque'].map((name) =>
      uniformLocation(gl, this.fillProgram, name)
    );
    this.lineModelLocation = uniformLocation(gl, this.lineProgram, 'model');
    this.lineProjectionLocation = uniformLocation(gl, this.lineProgram, 'projection');
    this.lineColorLocation = uniformLocation(gl, this.lineProgram, 'lineColor');
    this.lineViewportLocation = uniformLocation(gl, this.lineProgram, 'viewportSize');
    this.lineWidthLocation = uniformLocation(gl, this.lineProgram, 'lineWidth');
    this.lineDashLocation = uniformLocation(gl, this.lineProgram, 'dash');
    this.lineDepthBiasLocation = uniformLocation(gl, this.lineProgram, 'depthBias');
    this.lineVcModelLocation = uniformLocation(gl, this.lineVcProgram, 'model');
    this.lineVcProjectionLocation = uniformLocation(gl, this.lineVcProgram, 'projection');
    this.lineVcViewportLocation = uniformLocation(gl, this.lineVcProgram, 'viewportSize');
    this.lineVcWidthLocation = uniformLocation(gl, this.lineVcProgram, 'lineWidth');
    this.clipLocations = [
      this.depthProgram,
      this.fillProgram,
      this.lineProgram,
      this.lineVcProgram,
    ].map((program) => [
      uniformLocation(gl, program, 'clipMin'),
      uniformLocation(gl, program, 'clipMax'),
    ]);
  }
  //=============================================================================
  private allocateMeshResource(mesh: FigureWebGlMesh): CachedWebGlMesh {
    const gl = this.gl;
    const depthVao = gl.createVertexArray();
    const lineVao = gl.createVertexArray();
    const vertices = gl.createBuffer();
    const triangles = gl.createBuffer();
    const lineEndpoints = gl.createBuffer();
    const lineCorners = gl.createBuffer();
    if (!depthVao || !lineVao || !vertices || !triangles || !lineEndpoints || !lineCorners) {
      throw new Error('Cannot allocate WebGL mesh');
    }
    gl.bindVertexArray(depthVao);
    gl.bindBuffer(gl.ARRAY_BUFFER, vertices);
    gl.enableVertexAttribArray(0);
    gl.vertexAttribPointer(0, 3, gl.FLOAT, false, 12, 0);
    gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, triangles);

    gl.bindVertexArray(lineVao);
    gl.bindBuffer(gl.ARRAY_BUFFER, lineEndpoints);
    gl.enableVertexAttribArray(0);
    gl.vertexAttribPointer(0, 3, gl.FLOAT, false, 24, 0);
    gl.vertexAttribDivisor(0, 1);
    gl.enableVertexAttribArray(1);
    gl.vertexAttribPointer(1, 3, gl.FLOAT, false, 24, 12);
    gl.vertexAttribDivisor(1, 1);
    gl.bindBuffer(gl.ARRAY_BUFFER, lineCorners);
    gl.bufferData(gl.ARRAY_BUFFER, LINE_SEGMENT_CORNERS, gl.STATIC_DRAW);
    gl.enableVertexAttribArray(2);
    gl.vertexAttribPointer(2, 2, gl.FLOAT, false, 8, 0);
    gl.bindVertexArray(null);

    const resource = {
      revision: mesh.revision,
      depthVao,
      lineVao,
      vertices,
      triangles,
      lineEndpoints,
      lineCorners,
      triangleIndexType: gl.UNSIGNED_INT,
      triangleCount: 0,
      lineSegmentCount: 0,
      lineVertexColors: false,
      translucent: false,
      center: [0, 0, 0] as [number, number, number],
      outward: true,
      box: [0, 0, 0, 0, 0, 0],
      byteColors: false,
    };
    this.meshes.set(mesh.id, resource);
    return resource;
  }
  //=============================================================================
  private ensureFillResource(mesh: CachedWebGlMesh): void {
    if (mesh.fillVao && mesh.colors) return;
    const gl = this.gl;
    const fillVao = gl.createVertexArray();
    const colors = gl.createBuffer();
    if (!fillVao || !colors) throw new Error('Cannot allocate WebGL fill mesh');
    gl.bindVertexArray(fillVao);
    gl.bindBuffer(gl.ARRAY_BUFFER, mesh.vertices);
    gl.enableVertexAttribArray(0);
    gl.vertexAttribPointer(0, 3, gl.FLOAT, false, 12, 0);
    gl.bindBuffer(gl.ARRAY_BUFFER, colors);
    gl.enableVertexAttribArray(1);
    gl.vertexAttribPointer(1, 4, gl.FLOAT, false, 16, 0);
    gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, mesh.triangles);
    gl.bindVertexArray(null);
    mesh.fillVao = fillVao;
    mesh.colors = colors;
  }
  //=============================================================================
  // A second line VAO that binds per-vertex start/end colours (locations 3,4)
  // alongside the shared endpoints (0,1) and corners (2). Built lazily for the
  // coloured-line path; the colour buffer is filled in resource().
  private ensureLineVcResource(mesh: CachedWebGlMesh): void {
    if (mesh.lineVcVao && mesh.lineColors) return;
    const gl = this.gl;
    const lineVcVao = gl.createVertexArray();
    const lineColors = gl.createBuffer();
    if (!lineVcVao || !lineColors) throw new Error('Cannot allocate WebGL coloured line mesh');
    gl.bindVertexArray(lineVcVao);
    gl.bindBuffer(gl.ARRAY_BUFFER, mesh.lineEndpoints);
    gl.enableVertexAttribArray(0);
    gl.vertexAttribPointer(0, 3, gl.FLOAT, false, 24, 0);
    gl.vertexAttribDivisor(0, 1);
    gl.enableVertexAttribArray(1);
    gl.vertexAttribPointer(1, 3, gl.FLOAT, false, 24, 12);
    gl.vertexAttribDivisor(1, 1);
    gl.bindBuffer(gl.ARRAY_BUFFER, mesh.lineCorners);
    gl.enableVertexAttribArray(2);
    gl.vertexAttribPointer(2, 2, gl.FLOAT, false, 8, 0);
    gl.bindBuffer(gl.ARRAY_BUFFER, lineColors);
    gl.enableVertexAttribArray(3);
    gl.vertexAttribPointer(3, 4, gl.FLOAT, false, 32, 0);
    gl.vertexAttribDivisor(3, 1);
    gl.enableVertexAttribArray(4);
    gl.vertexAttribPointer(4, 4, gl.FLOAT, false, 32, 16);
    gl.vertexAttribDivisor(4, 1);
    gl.bindVertexArray(null);
    mesh.lineVcVao = lineVcVao;
    mesh.lineColors = lineColors;
  }
  //=============================================================================
  // A line VAO that also feeds the start distance of each segment (location 3), for
  // dashed lines; the distances are refreshed at every draw.
  private ensureLineDashResource(mesh: CachedWebGlMesh): void {
    if (mesh.lineDashVao && mesh.lineDistances) return;
    const gl = this.gl;
    const lineDashVao = gl.createVertexArray();
    const lineDistances = gl.createBuffer();
    if (!lineDashVao || !lineDistances) throw new Error('Cannot allocate WebGL dashed line mesh');
    gl.bindVertexArray(lineDashVao);
    gl.bindBuffer(gl.ARRAY_BUFFER, mesh.lineEndpoints);
    gl.enableVertexAttribArray(0);
    gl.vertexAttribPointer(0, 3, gl.FLOAT, false, 24, 0);
    gl.vertexAttribDivisor(0, 1);
    gl.enableVertexAttribArray(1);
    gl.vertexAttribPointer(1, 3, gl.FLOAT, false, 24, 12);
    gl.vertexAttribDivisor(1, 1);
    gl.bindBuffer(gl.ARRAY_BUFFER, mesh.lineCorners);
    gl.enableVertexAttribArray(2);
    gl.vertexAttribPointer(2, 2, gl.FLOAT, false, 8, 0);
    gl.bindBuffer(gl.ARRAY_BUFFER, lineDistances);
    gl.enableVertexAttribArray(3);
    gl.vertexAttribPointer(3, 1, gl.FLOAT, false, 4, 0);
    gl.vertexAttribDivisor(3, 1);
    gl.bindVertexArray(null);
    mesh.lineDashVao = lineDashVao;
    mesh.lineDistances = lineDistances;
  }
  //=============================================================================
  private resource(mesh: FigureWebGlMesh): CachedWebGlMesh {
    const cached = this.meshes.get(mesh.id);
    if (cached?.revision === mesh.revision) return cached;
    if (
      !mesh.positions ||
      (mesh.drawFaces && !mesh.vertexColors) ||
      !mesh.triangleIndices ||
      !mesh.lineIndices
    ) {
      throw new Error('WebGL mesh geometry unavailable');
    }
    const gl = this.gl;
    const resource = cached ?? this.allocateMeshResource(mesh);
    const positionsData =
      mesh.positions instanceof Float32Array ? mesh.positions : new Float32Array(mesh.positions);
    const triangleData =
      mesh.triangleIndices instanceof Uint16Array || mesh.triangleIndices instanceof Uint32Array
        ? mesh.triangleIndices
        : mesh.triangleIndexType === 'uint16'
          ? new Uint16Array(mesh.triangleIndices)
          : new Uint32Array(mesh.triangleIndices);
    gl.bindBuffer(gl.ARRAY_BUFFER, resource.vertices);
    gl.bufferData(gl.ARRAY_BUFFER, positionsData, gl.STATIC_DRAW);
    gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, resource.triangles);
    gl.bufferData(gl.ELEMENT_ARRAY_BUFFER, triangleData, gl.STATIC_DRAW);
    if (mesh.drawFaces && mesh.vertexColors) {
      this.ensureFillResource(resource);
      const colorData =
        mesh.vertexColors instanceof Float32Array || mesh.vertexColors instanceof Uint8Array
          ? mesh.vertexColors
          : new Float32Array(mesh.vertexColors);
      gl.bindBuffer(gl.ARRAY_BUFFER, resource.colors ?? null);
      gl.bufferData(gl.ARRAY_BUFFER, colorData, gl.STATIC_DRAW);
      // Byte colours are read normalized, so the shader sees 0..1 either way.
      const byteColors = colorData instanceof Uint8Array;
      resource.byteColors = byteColors;
      gl.bindVertexArray(resource.fillVao ?? null);
      gl.vertexAttribPointer(
        1,
        4,
        byteColors ? gl.UNSIGNED_BYTE : gl.FLOAT,
        byteColors,
        byteColors ? 4 : 16,
        0
      );
      gl.bindVertexArray(null);
      const opaque = byteColors ? 255 : 1;
      resource.translucent = false;
      for (let k = 3; k < colorData.length; k += 4) {
        if (colorData[k] < opaque) {
          resource.translucent = true;
          break;
        }
      }
      resource.orderKeys = undefined;
      resource.orderElements = undefined;
      if (resource.translucent) {
        const shape = meshShape(positionsData, triangleData);
        resource.center = shape.center;
        resource.outward = shape.outward;
        const order = meshTriangleKeys(positionsData, triangleData);
        resource.box = order.box;
        resource.orderKeys = order.keys;
        resource.orderElements =
          triangleData instanceof Uint32Array ? triangleData : Uint32Array.from(triangleData);
      }
    } else {
      resource.translucent = false;
      resource.orderKeys = undefined;
      resource.orderElements = undefined;
    }
    const lineData = expandLineSegmentEndpoints(positionsData, mesh.lineIndices);
    gl.bindBuffer(gl.ARRAY_BUFFER, resource.lineEndpoints);
    gl.bufferData(gl.ARRAY_BUFFER, lineData, gl.STATIC_DRAW);
    resource.lineVertexColors = false;
    if (mesh.lineVertexColors && mesh.vertexColors) {
      this.ensureLineVcResource(resource);
      const vcData =
        mesh.vertexColors instanceof Float32Array || mesh.vertexColors instanceof Uint8Array
          ? mesh.vertexColors
          : new Float32Array(mesh.vertexColors);
      const lineColorData = expandLineSegmentColors(vcData, mesh.lineIndices);
      gl.bindBuffer(gl.ARRAY_BUFFER, resource.lineColors ?? null);
      gl.bufferData(gl.ARRAY_BUFFER, lineColorData, gl.STATIC_DRAW);
      resource.lineVertexColors = true;
    }
    const dashed = (mesh.lineDash?.length ?? 0) > 0 && !resource.lineVertexColors;
    resource.positions = dashed ? positionsData : undefined;
    resource.lineIndices = dashed ? mesh.lineIndices : undefined;
    if (dashed) this.ensureLineDashResource(resource);
    resource.revision = mesh.revision;
    resource.triangleIndexType =
      triangleData instanceof Uint16Array ? gl.UNSIGNED_SHORT : gl.UNSIGNED_INT;
    resource.triangleCount = triangleData.length;
    resource.lineSegmentCount = lineData.length / 6;
    return resource;
  }
  //=============================================================================
  // Draws the faces of one mesh with the fill program, which the caller has bound; with
  // a run, that stretch of the elements last given to uploadMeshOrder.
  private drawMeshFaces(
    mesh: FigureWebGlMesh,
    resource: CachedWebGlMesh,
    dpr: number,
    run?: OrderedRun
  ): void {
    const gl = this.gl;
    this.setMeshViewport(mesh, dpr);
    gl.uniformMatrix4fv(this.fillModelLocation, false, mesh.model);
    gl.uniformMatrix4fv(this.fillProjectionLocation, false, layeredProjection(mesh));
    this.setClip(CLIP_FILL, mesh);
    if (run && resource.orderVao) {
      gl.bindVertexArray(resource.orderVao);
      gl.drawElements(gl.TRIANGLES, run.count, gl.UNSIGNED_INT, run.first * 4);
      return;
    }
    gl.bindVertexArray(resource.fillVao ?? null);
    gl.drawElements(gl.TRIANGLES, resource.triangleCount, resource.triangleIndexType, 0);
  }
  //=============================================================================
  // Viewport of a mesh in the target drawn into, scaled by its samples per pixel side.
  private setMeshViewport(mesh: FigureWebGlMesh, dpr: number): void {
    const [x, y, w, h] = mesh.viewport;
    const scale = this.viewportScale;
    this.gl.viewport(
      Math.round(x * dpr) * scale,
      Math.round(y * dpr) * scale,
      Math.round(w * dpr) * scale,
      Math.round(h * dpr) * scale
    );
  }
  //=============================================================================
  // Depth of the meshes drawn without faces, so they hide what lies behind them; the
  // caller has set the depth test and polygon offset.
  private drawDepthPrepass(meshes: FigureWebGlMesh[], dpr: number): void {
    const gl = this.gl;
    gl.useProgram(this.depthProgram);
    for (let i = 0; i < meshes.length; i++) {
      const mesh = meshes[i];
      const resource = this.renderResources[i];
      if (mesh.drawFaces || resource.triangleCount === 0) continue;
      this.setMeshViewport(mesh, dpr);
      gl.uniformMatrix4fv(this.depthModelLocation, false, mesh.model);
      gl.uniformMatrix4fv(this.depthProjectionLocation, false, layeredProjection(mesh));
      this.setClip(CLIP_DEPTH, mesh);
      gl.bindVertexArray(resource.depthVao);
      gl.drawElements(gl.TRIANGLES, resource.triangleCount, resource.triangleIndexType, 0);
    }
  }
  //=============================================================================
  // Lines of every mesh. Most use the uniform-colour program, a colormap wireframe the
  // per-vertex-colour sibling; widths are CSS pixels with a floor of one, like the 2-D canvas.
  private drawMeshLines(meshes: FigureWebGlMesh[], dpr: number): void {
    const gl = this.gl;
    // Device pixels of the target drawn into, which may hold more samples than the canvas.
    const pixel = dpr * this.viewportScale;
    gl.useProgram(this.lineProgram);
    let lineProgramKind: 'uniform' | 'vc' = 'uniform';
    for (let i = 0; i < meshes.length; i++) {
      const mesh = meshes[i];
      const resource = this.renderResources[i];
      if (resource.lineSegmentCount === 0) continue;
      const [, , w, h] = mesh.viewport;
      this.setMeshViewport(mesh, dpr);
      if (resource.lineVertexColors && resource.lineVcVao) {
        if (lineProgramKind !== 'vc') {
          gl.useProgram(this.lineVcProgram);
          lineProgramKind = 'vc';
        }
        gl.uniformMatrix4fv(this.lineVcModelLocation, false, mesh.model);
        gl.uniformMatrix4fv(this.lineVcProjectionLocation, false, layeredProjection(mesh));
        gl.uniform2f(this.lineVcViewportLocation, w * pixel, h * pixel);
        gl.uniform1f(this.lineVcWidthLocation, Math.max(1, mesh.lineWidth) * pixel);
        this.setClip(CLIP_LINE_VC, mesh);
        gl.bindVertexArray(resource.lineVcVao);
      } else {
        if (lineProgramKind !== 'uniform') {
          gl.useProgram(this.lineProgram);
          lineProgramKind = 'uniform';
        }
        gl.uniformMatrix4fv(this.lineModelLocation, false, mesh.model);
        gl.uniformMatrix4fv(this.lineProjectionLocation, false, layeredProjection(mesh));
        gl.uniform4fv(this.lineColorLocation, mesh.lineColor);
        gl.uniform2f(this.lineViewportLocation, w * pixel, h * pixel);
        gl.uniform1f(this.lineWidthLocation, Math.max(1, mesh.lineWidth) * pixel);
        gl.uniform1f(this.lineDepthBiasLocation, mesh.lineDepthBias ?? LINE_DEPTH_BIAS);
        this.setClip(CLIP_LINE, mesh);
        const dash = mesh.lineDash ?? [];
        if (dash.length && resource.lineDashVao && resource.positions && resource.lineIndices) {
          gl.uniform4fv(this.lineDashLocation, [
            (dash[0] ?? 0) * pixel,
            (dash[1] ?? 0) * pixel,
            (dash[2] ?? 0) * pixel,
            (dash[3] ?? 0) * pixel,
          ]);
          gl.bindBuffer(gl.ARRAY_BUFFER, resource.lineDistances ?? null);
          gl.bufferData(
            gl.ARRAY_BUFFER,
            lineSegmentStartDistances(
              resource.positions,
              resource.lineIndices,
              mesh.model,
              mesh.projection,
              w * pixel,
              h * pixel
            ),
            gl.DYNAMIC_DRAW
          );
          gl.bindVertexArray(resource.lineDashVao);
        } else {
          gl.uniform4fv(this.lineDashLocation, SOLID_LINE);
          gl.bindVertexArray(resource.lineVao);
        }
      }
      gl.drawArraysInstanced(gl.TRIANGLES, 0, 6, resource.lineSegmentCount);
    }
  }
  //=============================================================================
  // The opaque scene again, into the depth target the peeler has bound, with the passes,
  // polygon offset and depth writes of the canvas. Markers are left out.
  private drawOpaqueDepth(scene: OpaqueScene, dpr: number, scale: number): void {
    const gl = this.gl;
    this.setPeel(PEEL_OFF, scale);
    gl.enable(gl.POLYGON_OFFSET_FILL);
    gl.polygonOffset(1, 1);
    this.drawDepthPrepass(scene.meshes, dpr);
    gl.useProgram(this.fillProgram);
    for (let i = 0; i < scene.meshes.length; i++) {
      const mesh = scene.meshes[i];
      const resource = this.renderResources[i];
      if (!mesh.drawFaces || resource.triangleCount === 0 || !resource.fillVao) continue;
      if (!resource.translucent) this.drawMeshFaces(mesh, resource, dpr);
    }
    this.gridPainter?.drawFaces(scene.grids, dpr);
    gl.disable(gl.POLYGON_OFFSET_FILL);
    this.drawMeshLines(scene.meshes, dpr);
    this.gridPainter?.drawEdges(scene.grids, dpr);
  }
  //=============================================================================
  // Gives a mesh the element order its faces are drawn in next, beside its own triangles.
  private uploadMeshOrder(resource: CachedWebGlMesh, elements: Uint32Array): void {
    const gl = this.gl;
    if (!resource.orderVao || !resource.orderBuffer) {
      const orderVao = gl.createVertexArray();
      const orderBuffer = gl.createBuffer();
      if (!orderVao || !orderBuffer) throw new Error('Cannot allocate WebGL face order');
      resource.orderVao = orderVao;
      resource.orderBuffer = orderBuffer;
    }
    gl.bindVertexArray(resource.orderVao);
    gl.bindBuffer(gl.ARRAY_BUFFER, resource.vertices);
    gl.enableVertexAttribArray(0);
    gl.vertexAttribPointer(0, 3, gl.FLOAT, false, 12, 0);
    gl.bindBuffer(gl.ARRAY_BUFFER, resource.colors ?? null);
    gl.enableVertexAttribArray(1);
    const bytes = resource.byteColors;
    gl.vertexAttribPointer(1, 4, bytes ? gl.UNSIGNED_BYTE : gl.FLOAT, bytes, bytes ? 4 : 16, 0);
    gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, resource.orderBuffer);
    gl.bufferData(gl.ELEMENT_ARRAY_BUFFER, elements, gl.DYNAMIC_DRAW);
    gl.bindVertexArray(null);
  }
  //=============================================================================
  // Sets the box the current program cuts the mesh to; everything when it has none.
  private setClip(program: number, mesh: FigureWebGlMesh): void {
    const [lower, upper] = this.clipLocations[program];
    const clip = mesh.clip;
    if (clip && clip.length >= 6) {
      // Positions are float32: a point lying on a face of the box must stay in.
      const slack = [0, 2, 4].map((k) => Math.abs(clip[k + 1] - clip[k]) * 1e-4);
      this.gl.uniform4fv(lower, [clip[0] - slack[0], clip[2] - slack[1], clip[4] - slack[2], 0]);
      this.gl.uniform4fv(upper, [clip[1] + slack[0], clip[3] + slack[1], clip[5] + slack[2], 0]);
    } else {
      this.gl.uniform4fv(lower, NO_CLIP_LOWER);
      this.gl.uniform4fv(upper, NO_CLIP_UPPER);
    }
  }
  //=============================================================================
  private deleteMeshResource(mesh: CachedWebGlMesh): void {
    this.gl.deleteVertexArray(mesh.depthVao);
    if (mesh.fillVao) this.gl.deleteVertexArray(mesh.fillVao);
    this.gl.deleteVertexArray(mesh.lineVao);
    if (mesh.lineVcVao) this.gl.deleteVertexArray(mesh.lineVcVao);
    if (mesh.lineDashVao) this.gl.deleteVertexArray(mesh.lineDashVao);
    if (mesh.lineDistances) this.gl.deleteBuffer(mesh.lineDistances);
    if (mesh.orderVao) this.gl.deleteVertexArray(mesh.orderVao);
    if (mesh.orderBuffer) this.gl.deleteBuffer(mesh.orderBuffer);
    this.gl.deleteBuffer(mesh.vertices);
    if (mesh.colors) this.gl.deleteBuffer(mesh.colors);
    if (mesh.lineColors) this.gl.deleteBuffer(mesh.lineColors);
    this.gl.deleteBuffer(mesh.triangles);
    this.gl.deleteBuffer(mesh.lineEndpoints);
    this.gl.deleteBuffer(mesh.lineCorners);
  }
  //=============================================================================
  render(
    meshes: FigureWebGlMesh[],
    width: number,
    height: number,
    dpr: number,
    flush = false,
    grids: FigureSurfaceGrid[] = [],
    markers: MarkerSpriteBatch[] = []
  ): void {
    const gl = this.gl;
    const targetWidth = Math.max(1, Math.round(width * dpr));
    const targetHeight = Math.max(1, Math.round(height * dpr));
    if (this.canvas.width !== targetWidth || this.canvas.height !== targetHeight) {
      this.canvas.width = targetWidth;
      this.canvas.height = targetHeight;
    }
    this.activeMeshIds.clear();
    this.renderResources.length = meshes.length;
    for (let i = 0; i < meshes.length; i++) {
      this.activeMeshIds.add(meshes[i].id);
      this.renderResources[i] = this.resource(meshes[i]);
    }
    for (const [id, resource] of this.meshes) {
      if (this.activeMeshIds.has(id)) continue;
      this.deleteMeshResource(resource);
      this.meshes.delete(id);
    }
    if (grids.length > 0 && !this.gridPainter) {
      this.gridPainter = new SurfaceGridPainter(
        gl,
        (vertex, fragment) => linkProgram(gl, vertex, fragment),
        LINE_SEGMENT_CORNERS
      );
    }
    this.gridPainter?.sweep(new Set(grids.map((grid) => grid.id)));
    gl.clearColor(0, 0, 0, 0);
    gl.clearDepth(1);
    gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT | gl.STENCIL_BUFFER_BIT);
    gl.enable(gl.DEPTH_TEST);
    gl.depthFunc(gl.LEQUAL);
    gl.enable(gl.BLEND);
    // RGB is premultiplied by blending into the transparent canvas. Alpha must
    // accumulate coverage independently; multiplying it by SRC_ALPHA again
    // makes translucent faces too pale when the browser composites the canvas.
    gl.blendFuncSeparate(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA, gl.ONE, gl.ONE_MINUS_SRC_ALPHA);
    if (needsDepthPrepass(meshes)) {
      gl.colorMask(false, false, false, false);
      gl.enable(gl.POLYGON_OFFSET_FILL);
      gl.polygonOffset(1, 1);
      this.drawDepthPrepass(meshes, dpr);
      gl.colorMask(true, true, true, true);
      gl.disable(gl.POLYGON_OFFSET_FILL);
    }
    gl.depthMask(true);
    gl.useProgram(this.fillProgram);
    // Push filled faces back in depth so a mesh's own edge lines, which share the face-edge positions, win the LEQUAL test instead of dropping out on steep slopes.
    gl.enable(gl.POLYGON_OFFSET_FILL);
    gl.polygonOffset(1, 1);
    // Faces that let the scene show through wait for everything opaque to be drawn.
    const seeThrough: SeeThroughFaces[] = [];
    for (let i = 0; i < meshes.length; i++) {
      const mesh = meshes[i];
      const resource = this.renderResources[i];
      if (!mesh.drawFaces || resource.triangleCount === 0 || !resource.fillVao) continue;
      if (resource.translucent) {
        seeThrough.push({
          mesh,
          resource,
          range: boxDepthRange(resource.box, mesh.model, mesh.projection),
          outward: resource.outward,
          box: resource.box,
        });
        continue;
      }
      this.drawMeshFaces(mesh, resource, dpr);
    }
    const opaqueGrids: FigureSurfaceGrid[] = [];
    for (const grid of grids) {
      if (grid.faceMode !== 'none' && (grid.faceColor?.[3] ?? 1) < 1) {
        const box = gridPiece(grid)?.box;
        seeThrough.push({
          grid,
          range: box
            ? boxDepthRange(box, grid.model, grid.projection)
            : { near: -Infinity, far: Infinity },
          outward: gridShape(grid).outward,
          box,
        });
      } else {
        opaqueGrids.push(grid);
      }
    }
    this.gridPainter?.drawFaces(opaqueGrids, dpr);
    gl.disable(gl.POLYGON_OFFSET_FILL);
    // Lines usually leave the depth buffer alone; before see-through faces they write
    // it, so a face behind a line does not paint over it.
    gl.depthMask(seeThrough.length > 0);
    this.drawMeshLines(meshes, dpr);
    // The edges of a see-through surface wait for its faces, which would dim them.
    this.gridPainter?.drawEdges(opaqueGrids, dpr);
    gl.depthMask(true);
    if (markers.length > 0) {
      // After the lines, so a marker covers the line it sits on.
      if (!this.markerPainter) {
        this.markerPainter = new MarkerSpritePainter(gl, (vertex, fragment) =>
          linkProgram(gl, vertex, fragment)
        );
      }
      this.markerPainter.draw(markers, width, height, dpr);
    }
    if (seeThrough.length > 0) {
      // Farthest first, without writing depth: each face blends over what is behind it.
      gl.depthMask(false);
      gl.enable(gl.POLYGON_OFFSET_FILL);
      gl.polygonOffset(1, 1);
      const used = new Set<string>();
      const peeled = new Set<string>();
      const opaque: OpaqueScene = { meshes, grids: opaqueGrids };
      for (const group of depthGroups(seeThrough.map((item) => item.range))) {
        const items = group.map((index) => seeThrough[index]);
        const draw = seeThroughDraw(items.length, this.peeler !== null);
        if (draw === 'alone') {
          this.drawSeeThroughObject(items[0], dpr);
        } else if (draw === 'sorted' || !this.drawSeeThroughPeeled(items, opaque, dpr, peeled)) {
          this.drawSeeThroughTogether(items, dpr, used);
        }
      }
      for (const key of this.faceOrders.keys()) {
        if (!used.has(key)) this.faceOrders.delete(key);
      }
      this.peeler?.sweep(peeled);
      gl.disable(gl.POLYGON_OFFSET_FILL);
      gl.depthMask(true);
    } else {
      this.faceOrders.clear();
      this.peeler?.sweep(new Set());
    }
    gl.bindVertexArray(null);
    if (flush) gl.flush?.();
    this.renderResources.length = 0;
  }
  //=============================================================================
  // One see-through object alone in its depth range: within a closed shape the far side
  // is drawn before the near side, and the edges of a surface after its faces.
  private drawSeeThroughObject(item: SeeThroughFaces, dpr: number): void {
    const gl = this.gl;
    gl.enable(gl.CULL_FACE);
    for (const nearSide of [false, true]) {
      gl.cullFace(nearSide === item.outward ? gl.BACK : gl.FRONT);
      if (item.grid) {
        this.gridPainter?.drawFaces([item.grid], dpr);
      } else if (item.mesh && item.resource) {
        gl.useProgram(this.fillProgram);
        this.drawMeshFaces(item.mesh, item.resource, dpr);
      }
    }
    gl.disable(gl.CULL_FACE);
    if (item.grid) this.gridPainter?.drawEdges([item.grid], dpr);
  }
  //=============================================================================
  // See-through objects that overlap in depth: their triangles are sorted together,
  // farthest first, and drawn in runs of one object; the order is kept for the same view.
  private drawSeeThroughTogether(items: SeeThroughFaces[], dpr: number, used: Set<string>): void {
    const pieces: SortablePiece[] = [];
    const owners: SeeThroughFaces[] = [];
    for (const item of items) {
      const grid = item.grid;
      const piece = grid
        ? gridPiece(grid)
        : item.resource?.orderKeys && item.resource.orderElements
          ? { keys: item.resource.orderKeys, elements: item.resource.orderElements }
          : null;
      const owner = grid ?? item.mesh;
      if (!piece || !owner) {
        this.drawSeeThroughObject(item, dpr);
        continue;
      }
      pieces.push({
        keys: piece.keys,
        elements: piece.elements,
        model: owner.model,
        projection: owner.projection,
      });
      owners.push(item);
    }
    const key = seeThroughKey(owners);
    const view = pieces.map((piece) => `${piece.model}/${piece.projection}`).join('|');
    used.add(key);
    let known = this.faceOrders.get(key);
    if (!known || known.view !== view) {
      const order = orderPieces(pieces);
      order.elements.forEach((elements, k) => {
        const item = owners[k];
        if (item.grid) this.gridPainter?.setFaceOrder(item.grid, elements);
        else if (item.resource) this.uploadMeshOrder(item.resource, elements);
      });
      known = { view, runs: order.runs };
      this.faceOrders.set(key, known);
    }
    const gl = this.gl;
    for (const run of known.runs) {
      const item = owners[run.piece];
      if (item.grid) {
        this.gridPainter?.drawFaceRange(item.grid, dpr, run.first, run.count);
      } else if (item.mesh && item.resource) {
        gl.useProgram(this.fillProgram);
        this.drawMeshFaces(item.mesh, item.resource, dpr, run);
      }
    }
    const grids = owners.flatMap((item) => (item.grid ? [item.grid] : []));
    this.gridPainter?.drawEdges(grids, dpr);
  }
  //=============================================================================
  // See-through objects that overlap in depth, peeled so their faces blend in depth order
  // at each sample, behind the opaque scene. False when the context cannot peel: the
  // caller then sorts the faces.
  private drawSeeThroughPeeled(
    items: SeeThroughFaces[],
    opaque: OpaqueScene,
    dpr: number,
    peeled: Set<string>
  ): boolean {
    const gl = this.gl;
    if (this.peeler === undefined) {
      this.peeler = DepthPeeler.create(gl, (vertex, fragment) => linkProgram(gl, vertex, fragment));
      if (this.peeler) {
        gl.useProgram(this.fillProgram);
        gl.uniform1i(this.fillPeelLocations[1], PEEL_DEPTH_UNIT);
        gl.uniform1i(this.fillPeelLocations[2], PEEL_OPAQUE_UNIT);
      }
    }
    const peeler = this.peeler;
    if (!peeler) return false;
    const width = this.canvas.width;
    const height = this.canvas.height;
    const key = seeThroughKey(items);
    let rect: PixelRect = [0, 0, 0, 0];
    for (const item of items) {
      const owner = item.grid ?? item.mesh;
      if (!owner) continue;
      const viewport = owner.viewport.map((value) => Math.round(value * dpr));
      const [x, y, w, h] = viewport;
      const covered: PixelRect = item.box
        ? boxPixelRect(item.box, owner.model, owner.projection, viewport)
        : [x, y, x + w, y + h];
      rect = unionRect(rect, covered);
    }
    if (!peeler.begin(width, height, key, rect)) {
      // No layer targets: this context keeps sorted faces.
      peeler.destroy();
      this.peeler = null;
      return false;
    }
    peeled.add(key);
    if (peeler.beginOpaque()) this.drawOpaqueDepth(opaque, dpr, peeler.scale);
    const layers = peeler.layerCount();
    for (let k = 0; k < layers; k++) {
      peeler.beginLayer(k);
      this.setPeel(k === 0 ? PEEL_FIRST : PEEL_NEXT, peeler.scale);
      this.drawItemFaces(items, dpr);
      peeler.endLayer(k);
    }
    this.setPeel(PEEL_OFF, 1);
    peeler.beginCoverage();
    this.drawItemFaces(items, dpr);
    peeler.compositeOnto(width, height);
    const grids = items.flatMap((item) => (item.grid ? [item.grid] : []));
    this.gridPainter?.drawEdges(grids, dpr);
    return true;
  }
  //=============================================================================
  // The faces of each object, whole, with the fill programs as they are set.
  private drawItemFaces(items: SeeThroughFaces[], dpr: number): void {
    for (const item of items) {
      if (item.grid) {
        this.gridPainter?.drawFaces([item.grid], dpr);
      } else if (item.mesh && item.resource) {
        this.gl.useProgram(this.fillProgram);
        this.drawMeshFaces(item.mesh, item.resource, dpr);
      }
    }
  }
  //=============================================================================
  // Sets the peeling mode and the target scale of both fill programs.
  private setPeel(mode: number, scale: number): void {
    const gl = this.gl;
    gl.useProgram(this.fillProgram);
    gl.uniform1i(this.fillPeelLocations[0], mode);
    this.viewportScale = scale;
    if (this.gridPainter) {
      this.gridPainter.peelMode = mode;
      this.gridPainter.peelScale = scale;
    }
  }
  //=============================================================================
  destroy(): void {
    this.peeler?.destroy();
    this.peeler = undefined;
    this.faceOrders.clear();
    for (const mesh of this.meshes.values()) {
      this.deleteMeshResource(mesh);
    }
    this.meshes.clear();
    this.activeMeshIds.clear();
    this.renderResources.length = 0;
    this.gridPainter?.destroy();
    this.gl.deleteProgram(this.depthProgram);
    this.gl.deleteProgram(this.fillProgram);
    this.gl.deleteProgram(this.lineVcProgram);
    this.gl.deleteProgram(this.lineProgram);
  }
}
//=============================================================================
const isKnownBackend = (value: string | null): value is FigureWebGlBackend => value === 'webgl2';
// 'auto' resolves to WebGL2, the only backend; any other value is ignored.
export function requestedBackendForClient(
  queryValue: string | null,
  storedValue: string | null
): FigureWebGlBackend | 'auto' {
  if (isKnownBackend(queryValue)) return queryValue;
  if (isKnownBackend(storedValue)) return storedValue;
  return 'auto';
}
//=============================================================================
export const resolveRequestedBackend = (): FigureWebGlBackend | 'auto' => {
  const query = new URLSearchParams(window.location.search).get('renderer');
  const stored = window.localStorage.getItem('nelson.webRenderer');
  return requestedBackendForClient(query, stored);
};
//=============================================================================
function tryCreateWebGl2Renderer(canvas: FigureWebGlCanvasSource): FigureWebGlRenderer | null {
  try {
    return new WebGl2Renderer(canvas);
  } catch {
    return null;
  }
}
//=============================================================================
export async function createFigureWebGlRendererForCanvas(
  canvas: FigureWebGlCanvasSource,
  backend: FigureWebGlBackend | 'auto' = 'auto'
): Promise<FigureWebGlRenderer | null> {
  // Both requests name WebGL 2; null when the browser cannot create it.
  void backend;
  return tryCreateWebGl2Renderer(canvas);
}
//=============================================================================
export async function createFigureWebGlRenderer(
  canvas: HTMLCanvasElement,
  backend: FigureWebGlBackend | 'auto' = resolveRequestedBackend()
): Promise<FigureWebGlRenderer | null> {
  return createFigureWebGlRendererForCanvas(canvas, backend);
}
//=============================================================================
