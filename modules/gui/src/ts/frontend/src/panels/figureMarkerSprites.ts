//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Markers of a 3-D axes drawn by the GPU, in the depth buffer of the surfaces: a marker
// behind a surface is hidden, one in front is not. Each marker is a screen-space sprite
// placed at the pixel and depth the engine (or the local view) gave it.
import type { DrawPrimitive } from '../rpc/types';
import { markerGeometry } from './figureMarkers';
//=============================================================================
export interface MarkerSpriteBatch {
  shape: number;
  hasFace: boolean;
  hasEdge: boolean;
  // Outline width in page pixels.
  edgeWidth: number;
  count: number;
  // 20 bytes per marker: x, y and radius (float32, page pixels), fill RGBA, outline RGBA.
  data: Uint8Array;
  // Clip-space depth of each marker.
  depths: Float32Array;
  // Clip rectangle in page pixels, top-left origin; null for the whole figure.
  clip: [number, number, number, number] | null;
}
//=============================================================================
const MAX_SHAPE_POINTS = 12;
const MAX_SHAPE_SEGMENTS = 4;
// Meshes are drawn with a slightly shrunk depth and lines a hair nearer: markers go
// nearer still, so a marker covers the line it sits on.
const DEPTH_SHRINK = 1.0 - 1e-5;
const DEPTH_BIAS = 0.00004;
//=============================================================================
const bytesOf = (blob: string | Uint8Array): Uint8Array => {
  if (typeof blob !== 'string') return blob;
  const decoded = atob(blob);
  const bytes = new Uint8Array(decoded.length);
  for (let i = 0; i < decoded.length; i++) bytes[i] = decoded.charCodeAt(i);
  return bytes;
};
//=============================================================================
// Splits a display list into the marker batches the GPU draws and what stays flat.
// Only markers that carry their depth, so children of a 3-D axes, leave the list.
export function splitMarkerSprites(primitives: DrawPrimitive[]): {
  flat: DrawPrimitive[];
  batches: MarkerSpriteBatch[];
} {
  const flat: DrawPrimitive[] = [];
  const batches: MarkerSpriteBatch[] = [];
  type Clip = [number, number, number, number] | null;
  let clip: Clip = null;
  const stack: Clip[] = [];
  for (const primitive of primitives) {
    if (primitive.kind === 'clipSave') stack.push(clip);
    else if (primitive.kind === 'clipRestore') clip = stack.pop() ?? null;
    else if (primitive.kind === 'clip') clip = [primitive.x, primitive.y, primitive.w, primitive.h];
    if (primitive.kind !== 'points' || !primitive.depthsB64) {
      flat.push(primitive);
      continue;
    }
    const data = bytesOf(primitive.data);
    const depthBytes = bytesOf(primitive.depthsB64);
    const count = Math.min(Math.floor(data.byteLength / 20), Math.floor(depthBytes.byteLength / 4));
    if (count <= 0) {
      flat.push(primitive);
      continue;
    }
    batches.push({
      shape: primitive.shape,
      hasFace: primitive.hasFace,
      hasEdge: primitive.hasEdge,
      edgeWidth: primitive.edgeWidth,
      count,
      data,
      depths: new Float32Array(depthBytes.slice(0, count * 4).buffer),
      clip,
    });
  }
  return { flat, batches };
}
//=============================================================================
const VERTEX_SHADER = `#version 300 es
layout(location=0) in vec2 corner;
layout(location=1) in vec3 marker;
layout(location=2) in vec4 faceColor;
layout(location=3) in vec4 edgeColor;
layout(location=4) in float depth;
uniform vec2 canvasSize;
uniform float shapeExtent;
uniform float edgeWidth;
out vec2 local;
out float radius;
out vec4 face;
out vec4 edge;
void main() {
  float reach = marker.z * shapeExtent + edgeWidth * 0.5 + 1.0;
  vec2 offset = corner * reach;
  vec2 page = marker.xy + offset;
  gl_Position = vec4(
    page.x / canvasSize.x * 2.0 - 1.0,
    1.0 - page.y / canvasSize.y * 2.0,
    depth * ${DEPTH_SHRINK} - ${DEPTH_BIAS},
    1.0);
  local = offset;
  radius = marker.z;
  face = faceColor;
  edge = edgeColor;
}`;
//=============================================================================
const FRAGMENT_SHADER = `#version 300 es
precision highp float;
// 0 disc, 1 polygon, 2 strokes.
uniform int shapeKind;
uniform int shapeCount;
uniform vec2 shapePoints[${MAX_SHAPE_POINTS}];
uniform vec4 shapeSegments[${MAX_SHAPE_SEGMENTS}];
uniform float edgeWidth;
uniform float pixelRatio;
uniform bool hasFace;
uniform bool hasEdge;
in vec2 local;
in float radius;
in vec4 face;
in vec4 edge;
out vec4 color;
// Signed distance to the polygon outline, negative inside.
float polygonDistance(vec2 p) {
  float d = dot(p - shapePoints[0] * radius, p - shapePoints[0] * radius);
  float s = 1.0;
  for (int i = 0; i < ${MAX_SHAPE_POINTS}; i++) {
    if (i >= shapeCount) break;
    int j = i == 0 ? shapeCount - 1 : i - 1;
    vec2 a = shapePoints[i] * radius;
    vec2 b = shapePoints[j] * radius;
    vec2 e = b - a;
    vec2 w = p - a;
    vec2 q = w - e * clamp(dot(w, e) / dot(e, e), 0.0, 1.0);
    d = min(d, dot(q, q));
    bvec3 c = bvec3(p.y >= a.y, p.y < b.y, e.x * w.y > e.y * w.x);
    if (all(c) || all(not(c))) s = -s;
  }
  return s * sqrt(d);
}
float strokeDistance(vec2 p) {
  float d = 1.0e9;
  for (int i = 0; i < ${MAX_SHAPE_SEGMENTS}; i++) {
    if (i >= shapeCount) break;
    vec2 a = shapeSegments[i].xy * radius;
    vec2 b = shapeSegments[i].zw * radius;
    vec2 e = b - a;
    vec2 w = p - a;
    vec2 q = w - e * clamp(dot(w, e) / dot(e, e), 0.0, 1.0);
    d = min(d, length(q));
  }
  return d;
}
void main() {
  // Coverage ramps over one device pixel.
  float soft = 0.5 / pixelRatio;
  float fillCoverage = 0.0;
  float edgeCoverage = 0.0;
  if (shapeKind == 2) {
    float d = strokeDistance(local);
    edgeCoverage = clamp((edgeWidth * 0.5 - d) / (2.0 * soft) + 0.5, 0.0, 1.0);
  } else {
    float d = shapeKind == 0 ? length(local) - radius : polygonDistance(local);
    fillCoverage = clamp(-d / (2.0 * soft) + 0.5, 0.0, 1.0);
    edgeCoverage = clamp((edgeWidth * 0.5 - abs(d)) / (2.0 * soft) + 0.5, 0.0, 1.0);
  }
  float fa = hasFace ? face.a * fillCoverage : 0.0;
  float ea = hasEdge ? edge.a * edgeCoverage : 0.0;
  float alpha = ea + fa * (1.0 - ea);
  if (alpha < 0.01) discard;
  vec3 rgb = (edge.rgb * ea + face.rgb * fa * (1.0 - ea)) / alpha;
  color = vec4(rgb, alpha);
}`;
//=============================================================================
interface ShapeUniforms {
  kind: number;
  count: number;
  points: Float32Array;
  segments: Float32Array;
  extent: number;
}
//=============================================================================
// Unit outline of a marker shape, in the form the fragment shader measures.
export function markerShapeUniforms(shape: number): ShapeUniforms {
  const geometry = markerGeometry(shape, 0, 0, 1);
  const points = new Float32Array(MAX_SHAPE_POINTS * 2);
  const segments = new Float32Array(MAX_SHAPE_SEGMENTS * 4);
  if (geometry.kind === 'polygon') {
    let extent = 1;
    geometry.points.slice(0, MAX_SHAPE_POINTS).forEach((point, index) => {
      points[index * 2] = point[0];
      points[index * 2 + 1] = point[1];
      extent = Math.max(extent, Math.hypot(point[0], point[1]));
    });
    return {
      kind: 1,
      count: Math.min(geometry.points.length, MAX_SHAPE_POINTS),
      points,
      segments,
      extent,
    };
  }
  if (geometry.kind === 'strokes') {
    geometry.segments.slice(0, MAX_SHAPE_SEGMENTS).forEach((segment, index) => {
      segments.set(segment, index * 4);
    });
    return {
      kind: 2,
      count: Math.min(geometry.segments.length, MAX_SHAPE_SEGMENTS),
      points,
      segments,
      extent: Math.SQRT2,
    };
  }
  return { kind: 0, count: 0, points, segments, extent: 1 };
}
//=============================================================================
export class MarkerSpritePainter {
  private readonly program: WebGLProgram;
  private readonly vao: WebGLVertexArrayObject;
  private readonly corners: WebGLBuffer;
  private readonly markers: WebGLBuffer;
  private readonly depths: WebGLBuffer;
  private readonly locations: Record<string, WebGLUniformLocation | null> = {};
  private readonly shapes = new Map<number, ShapeUniforms>();
  constructor(
    private readonly gl: WebGL2RenderingContext,
    link: (vertex: string, fragment: string) => WebGLProgram
  ) {
    this.program = link(VERTEX_SHADER, FRAGMENT_SHADER);
    const vao = gl.createVertexArray();
    const corners = gl.createBuffer();
    const markers = gl.createBuffer();
    const depths = gl.createBuffer();
    if (!vao || !corners || !markers || !depths) throw new Error('Cannot allocate marker sprites');
    this.vao = vao;
    this.corners = corners;
    this.markers = markers;
    this.depths = depths;
    for (const name of [
      'canvasSize',
      'shapeExtent',
      'edgeWidth',
      'shapeKind',
      'shapeCount',
      'shapePoints',
      'shapeSegments',
      'pixelRatio',
      'hasFace',
      'hasEdge',
    ]) {
      this.locations[name] = gl.getUniformLocation(this.program, name);
    }
    gl.bindVertexArray(vao);
    gl.bindBuffer(gl.ARRAY_BUFFER, corners);
    gl.bufferData(
      gl.ARRAY_BUFFER,
      new Float32Array([-1, -1, 1, -1, -1, 1, -1, 1, 1, -1, 1, 1]),
      gl.STATIC_DRAW
    );
    gl.enableVertexAttribArray(0);
    gl.vertexAttribPointer(0, 2, gl.FLOAT, false, 8, 0);
    gl.bindBuffer(gl.ARRAY_BUFFER, markers);
    gl.enableVertexAttribArray(1);
    gl.vertexAttribPointer(1, 3, gl.FLOAT, false, 20, 0);
    gl.vertexAttribDivisor(1, 1);
    gl.enableVertexAttribArray(2);
    gl.vertexAttribPointer(2, 4, gl.UNSIGNED_BYTE, true, 20, 12);
    gl.vertexAttribDivisor(2, 1);
    gl.enableVertexAttribArray(3);
    gl.vertexAttribPointer(3, 4, gl.UNSIGNED_BYTE, true, 20, 16);
    gl.vertexAttribDivisor(3, 1);
    gl.bindBuffer(gl.ARRAY_BUFFER, depths);
    gl.enableVertexAttribArray(4);
    gl.vertexAttribPointer(4, 1, gl.FLOAT, false, 4, 0);
    gl.vertexAttribDivisor(4, 1);
    gl.bindVertexArray(null);
  }
  //=============================================================================
  // Draws the batches over what the depth buffer already holds; markers write depth.
  draw(batches: MarkerSpriteBatch[], width: number, height: number, dpr: number): void {
    if (!batches.length) return;
    const gl = this.gl;
    gl.useProgram(this.program);
    gl.bindVertexArray(this.vao);
    gl.viewport(0, 0, Math.round(width * dpr), Math.round(height * dpr));
    gl.uniform2f(this.locations.canvasSize, width, height);
    gl.uniform1f(this.locations.pixelRatio, dpr);
    gl.depthMask(true);
    for (const batch of batches) {
      let shape = this.shapes.get(batch.shape);
      if (!shape) {
        shape = markerShapeUniforms(batch.shape);
        this.shapes.set(batch.shape, shape);
      }
      if (batch.clip) {
        const [x, y, w, h] = batch.clip;
        gl.enable(gl.SCISSOR_TEST);
        gl.scissor(
          Math.round(x * dpr),
          Math.round((height - y - h) * dpr),
          Math.max(0, Math.round(w * dpr)),
          Math.max(0, Math.round(h * dpr))
        );
      } else {
        gl.disable(gl.SCISSOR_TEST);
      }
      gl.uniform1i(this.locations.shapeKind, shape.kind);
      gl.uniform1i(this.locations.shapeCount, shape.count);
      gl.uniform2fv(this.locations.shapePoints, shape.points);
      gl.uniform4fv(this.locations.shapeSegments, shape.segments);
      gl.uniform1f(this.locations.shapeExtent, shape.extent);
      gl.uniform1f(this.locations.edgeWidth, batch.hasEdge ? batch.edgeWidth || 1 : 0);
      gl.uniform1i(this.locations.hasFace, batch.hasFace ? 1 : 0);
      gl.uniform1i(this.locations.hasEdge, batch.hasEdge ? 1 : 0);
      gl.bindBuffer(gl.ARRAY_BUFFER, this.markers);
      gl.bufferData(gl.ARRAY_BUFFER, batch.data.subarray(0, batch.count * 20), gl.DYNAMIC_DRAW);
      gl.bindBuffer(gl.ARRAY_BUFFER, this.depths);
      gl.bufferData(gl.ARRAY_BUFFER, batch.depths, gl.DYNAMIC_DRAW);
      gl.drawArraysInstanced(gl.TRIANGLES, 0, 6, batch.count);
    }
    gl.disable(gl.SCISSOR_TEST);
    gl.bindVertexArray(null);
  }
  //=============================================================================
  destroy(): void {
    this.gl.deleteVertexArray(this.vao);
    this.gl.deleteBuffer(this.corners);
    this.gl.deleteBuffer(this.markers);
    this.gl.deleteBuffer(this.depths);
    this.gl.deleteProgram(this.program);
  }
}
//=============================================================================
