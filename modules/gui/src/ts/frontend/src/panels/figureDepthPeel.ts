//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Depth peeling of see-through objects that cross: off-screen layers, nearest first, added
// front to back, then blended over the canvas samples the objects cover. The opaque scene
// is drawn again into a depth target of its own, so the canvas depth is never read.
//=============================================================================
export const PEEL_LAYERS_MIN = 2;
export const PEEL_LAYERS_MAX = 8;
// The layer targets hold two samples per canvas pixel side while they stay under this size.
const PEEL_MEMORY_BUDGET = 2_600_000;
// A frame peels two samples per pixel side while its samples of all layers stay under this.
const PEEL_SAMPLE_BUDGET = 4_000_000;
// Texture units of the layer depth and of the opaque scene depth.
export const PEEL_DEPTH_UNIT = 6;
export const PEEL_OPAQUE_UNIT = 7;
// Values of the peelMode uniform: off, first layer, later layers.
export const PEEL_OFF = 0;
export const PEEL_FIRST = 1;
export const PEEL_NEXT = 2;
//=============================================================================
// Fragment code shared by the fill programs: drops a fragment hidden by the opaque scene
// or not behind the layer peeled before. Both depths have the samples of the layers.
// A depth read back can differ from gl_FragCoord.z by a few units of the last place (Metal):
// within PEEL_DEPTH_TOLERANCE a fragment is the layer peeled before, not the next one.
export const PEEL_DEPTH_TOLERANCE = 1e-6;
export const PEEL_FRAGMENT_GLSL = `
  uniform int peelMode;
  uniform highp sampler2D peelDepth;
  uniform highp sampler2D peelOpaque;
  void peelTest() {
    if (peelMode == 0) return;
    ivec2 sampleAt = ivec2(gl_FragCoord.xy);
    if (gl_FragCoord.z > texelFetch(peelOpaque, sampleAt, 0).r + ${PEEL_DEPTH_TOLERANCE.toExponential()})
      discard;
    if (peelMode == 2
        && gl_FragCoord.z <= texelFetch(peelDepth, sampleAt, 0).r + ${PEEL_DEPTH_TOLERANCE.toExponential()})
      discard;
  }
`;
//=============================================================================
// One triangle that covers the viewport.
const FULL_SCREEN_VERTEX = `#version 300 es
  void main() {
    gl_Position = vec4(float((gl_VertexID & 1) << 2) - 1.0, float((gl_VertexID & 2) << 1) - 1.0,
      0.0, 1.0);
  }`;
// A peeled layer, premultiplied, to add under the layers in front of it.
const UNDER_FRAGMENT = `#version 300 es
  precision highp float;
  uniform highp sampler2D layer;
  out vec4 color;
  void main() {
    vec4 c = texelFetch(layer, ivec2(gl_FragCoord.xy), 0);
    color = vec4(c.rgb * c.a, c.a);
  }`;
// The layers of each canvas pixel: the mean of its covered samples. A pixel whose samples
// are all empty, at the outline, takes the strongest of its neighbours.
const COMPOSITE_FRAGMENT = `#version 300 es
  precision highp float;
  precision highp int;
  uniform highp sampler2D accum;
  uniform int scale;
  // Last sample of the canvas in the layers.
  uniform ivec2 last;
  out vec4 color;
  vec4 pixelMean(ivec2 pixel, out float count) {
    vec4 sum = vec4(0.0);
    count = 0.0;
    for (int dy = 0; dy < 2; dy++) {
      for (int dx = 0; dx < 2; dx++) {
        if (dx >= scale || dy >= scale) continue;
        vec4 value = texelFetch(accum, clamp(pixel * scale + ivec2(dx, dy), ivec2(0), last), 0);
        if (value.a > 0.0) {
          sum += value;
          count += 1.0;
        }
      }
    }
    return count > 0.0 ? sum / count : vec4(0.0);
  }
  void main() {
    ivec2 pixel = ivec2(gl_FragCoord.xy);
    float count;
    vec4 mean = pixelMean(pixel, count);
    if (count == 0.0) {
      for (int dy = -1; dy <= 1; dy++) {
        for (int dx = -1; dx <= 1; dx++) {
          float other;
          vec4 near = pixelMean(pixel + ivec2(dx, dy), other);
          if (near.a > mean.a) mean = near;
        }
      }
    }
    color = mean;
  }`;
//=============================================================================
// How a group of see-through objects is drawn: a lone object far side then near side,
// objects that overlap peeled when the context can, else with their faces sorted.
export function seeThroughDraw(count: number, canPeel: boolean): 'alone' | 'peeled' | 'sorted' {
  if (count <= 1) return 'alone';
  return canPeel ? 'peeled' : 'sorted';
}
//=============================================================================
// Most samples per side of a canvas pixel the layer targets hold.
export function peelMaxScale(width: number, height: number, budget = PEEL_MEMORY_BUDGET): number {
  return width * height * 4 <= budget ? 2 : 1;
}
//=============================================================================
// Samples per pixel side for a frame peeling some layers over an area of pixels: two, for
// smooth crossings inside the objects, while the work stays small, else one.
export function peelFrameScale(
  maxScale: number,
  area: number,
  layers: number,
  budget = PEEL_SAMPLE_BUDGET
): number {
  return maxScale >= 2 && area * 4 * layers <= budget ? 2 : 1;
}
//=============================================================================
// A rectangle of pixels from (x0, y0) included to (x1, y1) excluded, origin at the bottom.
export type PixelRect = [number, number, number, number];
// Pixels of a viewport [x, y, width, height] a box [xmin, xmax, ymin, ymax, zmin, zmax]
// covers under a view, plus a margin; the whole viewport when a corner is behind the eye.
export function boxPixelRect(
  box: ArrayLike<number>,
  model: ArrayLike<number>,
  projection: ArrayLike<number>,
  viewport: ArrayLike<number>,
  margin = 2
): PixelRect {
  const [vx, vy, vw, vh] = [viewport[0], viewport[1], viewport[2], viewport[3]];
  const whole: PixelRect = [vx, vy, vx + vw, vy + vh];
  // Rows of projection * model that give the clip x, y and w of a point.
  const row = (r: number): number[] =>
    [0, 1, 2, 3].map(
      (column) =>
        projection[r] * model[column * 4] +
        projection[4 + r] * model[column * 4 + 1] +
        projection[8 + r] * model[column * 4 + 2] +
        projection[12 + r] * model[column * 4 + 3]
    );
  const [rx, ry, rw] = [row(0), row(1), row(3)];
  let x0 = Infinity;
  let y0 = Infinity;
  let x1 = -Infinity;
  let y1 = -Infinity;
  for (let corner = 0; corner < 8; corner++) {
    const x = box[corner & 1 ? 1 : 0];
    const y = box[corner & 2 ? 3 : 2];
    const z = box[corner & 4 ? 5 : 4];
    const w = rw[0] * x + rw[1] * y + rw[2] * z + rw[3];
    if (!(w > 1e-9) || !Number.isFinite(w)) return whole;
    const px = vx + ((rx[0] * x + rx[1] * y + rx[2] * z + rx[3]) / w + 1) * 0.5 * vw;
    const py = vy + ((ry[0] * x + ry[1] * y + ry[2] * z + ry[3]) / w + 1) * 0.5 * vh;
    if (!Number.isFinite(px) || !Number.isFinite(py)) return whole;
    x0 = Math.min(x0, px);
    y0 = Math.min(y0, py);
    x1 = Math.max(x1, px);
    y1 = Math.max(y1, py);
  }
  const rect: PixelRect = [
    Math.max(vx, Math.floor(x0) - margin),
    Math.max(vy, Math.floor(y0) - margin),
    Math.min(vx + vw, Math.ceil(x1) + margin),
    Math.min(vy + vh, Math.ceil(y1) + margin),
  ];
  return rect[2] > rect[0] && rect[3] > rect[1] ? rect : [vx, vy, vx, vy];
}
//=============================================================================
// The smallest rectangle holding both; an empty rectangle adds nothing.
export function unionRect(a: PixelRect, b: PixelRect): PixelRect {
  if (a[2] <= a[0] || a[3] <= a[1]) return b;
  if (b[2] <= b[0] || b[3] <= b[1]) return a;
  return [Math.min(a[0], b[0]), Math.min(a[1], b[1]), Math.max(a[2], b[2]), Math.max(a[3], b[3])];
}
//=============================================================================
// Layers to peel next time from which layers drawn last time had fragments (null while
// unknown): one spare past the last filled layer, all of them when the last one was filled.
export function nextLayerCount(drawn: number, filled: (boolean | null)[]): number {
  if (filled.length < drawn || filled.some((value) => value === null)) {
    return Math.max(PEEL_LAYERS_MIN, Math.min(PEEL_LAYERS_MAX, drawn));
  }
  let last = -1;
  for (let k = 0; k < drawn; k++) if (filled[k]) last = k;
  if (last === drawn - 1) return PEEL_LAYERS_MAX;
  return Math.max(PEEL_LAYERS_MIN, Math.min(PEEL_LAYERS_MAX, last + 2));
}
//=============================================================================
// Layer count of a group of objects, and the queries that tell which layers were filled.
type PeelGroup = { layers: number; queries: WebGLQuery[]; drawn: number; pending: boolean };
type Targets = {
  width: number;
  height: number;
  scale: number;
  textures: WebGLTexture[];
  framebuffers: WebGLFramebuffer[];
  layer: WebGLTexture;
  depths: [WebGLTexture, WebGLTexture];
  accum: WebGLTexture;
  opaque: WebGLTexture;
  layerFramebuffers: [WebGLFramebuffer, WebGLFramebuffer];
  accumFramebuffer: WebGLFramebuffer;
  opaqueFramebuffer: WebGLFramebuffer;
};
//=============================================================================
export class DepthPeeler {
  private readonly under: WebGLProgram;
  private readonly composite: WebGLProgram;
  private readonly accumLocation: WebGLUniformLocation | null;
  private readonly scaleLocation: WebGLUniformLocation | null;
  private readonly lastLocation: WebGLUniformLocation | null;
  // Samples per pixel side of the group begun last.
  private frameScale = 1;
  private readonly emptyVao: WebGLVertexArrayObject;
  private targets: Targets | null = null;
  private readonly groups = new Map<string, PeelGroup>();
  private group: PeelGroup | null = null;
  // Canvas pixels the group begun last can cover: every pass is cut to them.
  private rect: PixelRect = [0, 0, 0, 0];
  // Pixels and scale of the opaque depth drawn in this frame, which later groups reuse.
  private opaqueDrawn: { scale: number; rect: PixelRect } | null = null;
  private constructor(
    private readonly gl: WebGL2RenderingContext,
    link: (vertex: string, fragment: string) => WebGLProgram
  ) {
    this.under = link(FULL_SCREEN_VERTEX, UNDER_FRAGMENT);
    this.composite = link(FULL_SCREEN_VERTEX, COMPOSITE_FRAGMENT);
    this.accumLocation = gl.getUniformLocation(this.composite, 'accum');
    this.scaleLocation = gl.getUniformLocation(this.composite, 'scale');
    this.lastLocation = gl.getUniformLocation(this.composite, 'last');
    const layerLocation = gl.getUniformLocation(this.under, 'layer');
    gl.useProgram(this.under);
    gl.uniform1i(layerLocation, PEEL_DEPTH_UNIT);
    gl.useProgram(this.composite);
    gl.uniform1i(this.accumLocation, PEEL_DEPTH_UNIT);
    const emptyVao = gl.createVertexArray();
    if (!emptyVao) throw new Error('Cannot allocate WebGL depth peeling');
    this.emptyVao = emptyVao;
  }
  //=============================================================================
  // A peeler for a context with a stencil buffer, or null when it cannot peel.
  static create(
    gl: WebGL2RenderingContext,
    link: (vertex: string, fragment: string) => WebGLProgram
  ): DepthPeeler | null {
    try {
      if (!gl.getContextAttributes()?.stencil) return null;
      return new DepthPeeler(gl, link);
    } catch {
      return null;
    }
  }
  //=============================================================================
  // Sizes the layers and empties their sum within the pixels the group can cover. False
  // when the targets cannot be created.
  begin(width: number, height: number, key: string, rect: PixelRect): boolean {
    const gl = this.gl;
    const maxScale = peelMaxScale(width, height);
    if (
      !this.targets ||
      this.targets.width !== width ||
      this.targets.height !== height ||
      this.targets.scale !== maxScale
    ) {
      this.releaseTargets();
      // Half floats keep the sum of the layers as exact as blending on the canvas.
      const halfFloat = gl.getExtension('EXT_color_buffer_float') !== null;
      this.targets =
        (halfFloat ? this.allocate(width, height, maxScale, gl.RGBA16F) : null) ??
        this.allocate(width, height, maxScale, gl.RGBA8);
      if (!this.targets) return false;
      this.opaqueDrawn = null;
    }
    const targets = this.targets;
    const x0 = Math.max(0, rect[0]);
    const y0 = Math.max(0, rect[1]);
    const x1 = Math.max(x0, Math.min(width, rect[2]));
    const y1 = Math.max(y0, Math.min(height, rect[3]));
    this.rect = [x0, y0, x1, y1];
    this.group = this.groupState(key);
    const scale = peelFrameScale(targets.scale, (x1 - x0) * (y1 - y0), this.group.layers);
    this.frameScale = scale;
    gl.enable(gl.SCISSOR_TEST);
    gl.bindFramebuffer(gl.FRAMEBUFFER, targets.accumFramebuffer);
    this.cut(scale);
    gl.clearColor(0, 0, 0, 0);
    gl.clear(gl.COLOR_BUFFER_BIT);
    return true;
  }
  //=============================================================================
  // Binds the opaque depth target, cleared within the pixels of the group, with the depth
  // state of the canvas passes. False when an earlier group of this frame drew it already.
  beginOpaque(): boolean {
    const gl = this.gl;
    const targets = this.targets;
    if (!targets) return false;
    const [x0, y0, x1, y1] = this.rect;
    const drawn = this.opaqueDrawn;
    if (
      drawn &&
      drawn.scale === this.frameScale &&
      drawn.rect[0] <= x0 &&
      drawn.rect[1] <= y0 &&
      drawn.rect[2] >= x1 &&
      drawn.rect[3] >= y1
    ) {
      return false;
    }
    this.opaqueDrawn = { scale: this.frameScale, rect: this.rect };
    // A target still bound for sampling would make WebGL refuse the draws into it.
    gl.activeTexture(gl.TEXTURE0 + PEEL_OPAQUE_UNIT);
    gl.bindTexture(gl.TEXTURE_2D, null);
    gl.activeTexture(gl.TEXTURE0);
    gl.bindFramebuffer(gl.FRAMEBUFFER, targets.opaqueFramebuffer);
    this.cut(this.frameScale);
    gl.depthMask(true);
    gl.clearDepth(1);
    gl.clear(gl.DEPTH_BUFFER_BIT);
    gl.enable(gl.DEPTH_TEST);
    gl.depthFunc(gl.LEQUAL);
    return true;
  }
  //=============================================================================
  // Cuts the passes drawn next to the pixels of the group, in samples of the given scale.
  private cut(scale: number): void {
    const [x0, y0, x1, y1] = this.rect;
    this.gl.scissor(x0 * scale, y0 * scale, (x1 - x0) * scale, (y1 - y0) * scale);
  }
  //=============================================================================
  // Layers to peel for the group begun last.
  layerCount(): number {
    return this.group?.layers ?? PEEL_LAYERS_MAX;
  }
  //=============================================================================
  // Samples per pixel side of the group begun last.
  get scale(): number {
    return this.frameScale;
  }
  //=============================================================================
  // Binds the target of layer k, the depth of the layer before and the opaque depth.
  beginLayer(k: number): void {
    const gl = this.gl;
    const targets = this.targets;
    if (!targets) return;
    gl.bindFramebuffer(gl.FRAMEBUFFER, targets.layerFramebuffers[k & 1]);
    this.cut(this.frameScale);
    // The depth is cleared only while it may be written.
    gl.depthMask(true);
    gl.clearColor(0, 0, 0, 0);
    gl.clearDepth(1);
    gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);
    gl.enable(gl.DEPTH_TEST);
    gl.depthFunc(gl.LESS);
    gl.disable(gl.BLEND);
    gl.disable(gl.POLYGON_OFFSET_FILL);
    gl.activeTexture(gl.TEXTURE0 + PEEL_DEPTH_UNIT);
    gl.bindTexture(gl.TEXTURE_2D, targets.depths[(k + 1) & 1]);
    gl.activeTexture(gl.TEXTURE0 + PEEL_OPAQUE_UNIT);
    gl.bindTexture(gl.TEXTURE_2D, targets.opaque);
    gl.activeTexture(gl.TEXTURE0);
    const group = this.group;
    if (group && !group.pending) {
      group.queries[k] ??= gl.createQuery() as WebGLQuery;
      gl.beginQuery(gl.ANY_SAMPLES_PASSED_CONSERVATIVE, group.queries[k]);
    }
  }
  //=============================================================================
  // Adds layer k under the layers in front of it.
  endLayer(k: number): void {
    const gl = this.gl;
    const targets = this.targets;
    if (!targets) return;
    const group = this.group;
    if (group && !group.pending) {
      gl.endQuery(gl.ANY_SAMPLES_PASSED_CONSERVATIVE);
      group.drawn = k + 1;
    }
    gl.bindFramebuffer(gl.FRAMEBUFFER, targets.accumFramebuffer);
    gl.viewport(0, 0, targets.width * this.frameScale, targets.height * this.frameScale);
    gl.disable(gl.DEPTH_TEST);
    gl.depthMask(false);
    gl.enable(gl.BLEND);
    gl.blendFuncSeparate(gl.ONE_MINUS_DST_ALPHA, gl.ONE, gl.ONE_MINUS_DST_ALPHA, gl.ONE);
    gl.useProgram(this.under);
    gl.activeTexture(gl.TEXTURE0 + PEEL_DEPTH_UNIT);
    gl.bindTexture(gl.TEXTURE_2D, targets.layer);
    gl.activeTexture(gl.TEXTURE0);
    gl.bindVertexArray(this.emptyVao);
    gl.drawArrays(gl.TRIANGLES, 0, 3);
  }
  //=============================================================================
  // Back on the canvas: the faces drawn next mark the samples they cover in the stencil.
  beginCoverage(): void {
    const gl = this.gl;
    const group = this.group;
    if (group && !group.pending && group.drawn > 0) group.pending = true;
    gl.bindFramebuffer(gl.FRAMEBUFFER, null);
    this.cut(1);
    gl.enable(gl.STENCIL_TEST);
    gl.stencilMask(0xff);
    gl.stencilFunc(gl.ALWAYS, 1, 0xff);
    gl.stencilOp(gl.KEEP, gl.KEEP, gl.REPLACE);
    gl.colorMask(false, false, false, false);
    gl.enable(gl.DEPTH_TEST);
    gl.depthFunc(gl.LEQUAL);
    gl.depthMask(false);
    gl.enable(gl.POLYGON_OFFSET_FILL);
    gl.polygonOffset(1, 1);
  }
  //=============================================================================
  // Blends the layers over the marked samples, clears the marks and restores the blending
  // of see-through faces.
  compositeOnto(width: number, height: number): void {
    const gl = this.gl;
    const targets = this.targets;
    gl.colorMask(true, true, true, true);
    if (targets) {
      gl.disable(gl.DEPTH_TEST);
      gl.stencilFunc(gl.EQUAL, 1, 0xff);
      gl.stencilOp(gl.KEEP, gl.KEEP, gl.ZERO);
      gl.enable(gl.BLEND);
      gl.blendFuncSeparate(gl.ONE, gl.ONE_MINUS_SRC_ALPHA, gl.ONE, gl.ONE_MINUS_SRC_ALPHA);
      gl.useProgram(this.composite);
      gl.uniform1i(this.scaleLocation, this.frameScale);
      gl.uniform2i(
        this.lastLocation,
        targets.width * this.frameScale - 1,
        targets.height * this.frameScale - 1
      );
      gl.activeTexture(gl.TEXTURE0 + PEEL_DEPTH_UNIT);
      gl.bindTexture(gl.TEXTURE_2D, targets.accum);
      gl.activeTexture(gl.TEXTURE0);
      gl.viewport(0, 0, width, height);
      gl.bindVertexArray(this.emptyVao);
      gl.drawArrays(gl.TRIANGLES, 0, 3);
    }
    gl.disable(gl.STENCIL_TEST);
    gl.disable(gl.SCISSOR_TEST);
    gl.enable(gl.DEPTH_TEST);
    gl.depthFunc(gl.LEQUAL);
    gl.enable(gl.BLEND);
    gl.blendFuncSeparate(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA, gl.ONE, gl.ONE_MINUS_SRC_ALPHA);
    this.group = null;
  }
  //=============================================================================
  // Forgets the groups not drawn in the last frame, and frees the layers when none was.
  sweep(used: Set<string>): void {
    this.opaqueDrawn = null;
    for (const [key, group] of this.groups) {
      if (used.has(key)) continue;
      for (const query of group.queries) if (query) this.gl.deleteQuery(query);
      this.groups.delete(key);
    }
    if (used.size === 0) this.releaseTargets();
  }
  //=============================================================================
  destroy(): void {
    this.sweep(new Set());
    this.gl.deleteProgram(this.under);
    this.gl.deleteProgram(this.composite);
    this.gl.deleteVertexArray(this.emptyVao);
  }
  //=============================================================================
  // The state of a group, with its layer count updated from the queries of the last frame
  // once their results have arrived.
  private groupState(key: string): PeelGroup {
    const gl = this.gl;
    let group = this.groups.get(key);
    if (!group) {
      group = { layers: PEEL_LAYERS_MAX, queries: [], drawn: 0, pending: false };
      this.groups.set(key, group);
    }
    if (group.pending) {
      const queries = group.queries.slice(0, group.drawn);
      if (queries.every((query) => gl.getQueryParameter(query, gl.QUERY_RESULT_AVAILABLE))) {
        const filled = queries.map((query) =>
          Boolean(gl.getQueryParameter(query, gl.QUERY_RESULT))
        );
        group.layers = nextLayerCount(group.drawn, filled);
        group.pending = false;
        group.drawn = 0;
      }
    }
    return group;
  }
  //=============================================================================
  private allocate(
    width: number,
    height: number,
    scale: number,
    accumFormat: number
  ): Targets | null {
    const gl = this.gl;
    const textures: WebGLTexture[] = [];
    const framebuffers: WebGLFramebuffer[] = [];
    const texture = (w: number, h: number, format: number): WebGLTexture => {
      const created = gl.createTexture();
      if (!created) throw new Error('Cannot allocate WebGL peeling texture');
      textures.push(created);
      gl.bindTexture(gl.TEXTURE_2D, created);
      gl.texStorage2D(gl.TEXTURE_2D, 1, format, w, h);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, gl.NEAREST);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, gl.NEAREST);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE);
      return created;
    };
    const framebuffer = (
      color: WebGLTexture | null,
      depth: WebGLTexture | null,
      depthAttachment: number
    ): WebGLFramebuffer => {
      const created = gl.createFramebuffer();
      if (!created) throw new Error('Cannot allocate WebGL peeling target');
      framebuffers.push(created);
      gl.bindFramebuffer(gl.FRAMEBUFFER, created);
      if (color) {
        gl.framebufferTexture2D(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT0, gl.TEXTURE_2D, color, 0);
      } else {
        gl.drawBuffers([gl.NONE]);
        gl.readBuffer(gl.NONE);
      }
      if (depth) gl.framebufferTexture2D(gl.FRAMEBUFFER, depthAttachment, gl.TEXTURE_2D, depth, 0);
      if (gl.checkFramebufferStatus(gl.FRAMEBUFFER) !== gl.FRAMEBUFFER_COMPLETE) {
        throw new Error('WebGL peeling target incomplete');
      }
      return created;
    };
    try {
      const w = width * scale;
      const h = height * scale;
      const layer = texture(w, h, gl.RGBA8);
      const depths: [WebGLTexture, WebGLTexture] = [
        texture(w, h, gl.DEPTH_COMPONENT32F),
        texture(w, h, gl.DEPTH_COMPONENT32F),
      ];
      const accum = texture(w, h, accumFormat);
      // The opaque scene, drawn again at the samples of the layers.
      const opaque = texture(w, h, gl.DEPTH_COMPONENT32F);
      const targets: Targets = {
        width,
        height,
        scale,
        textures,
        framebuffers,
        layer,
        depths,
        accum,
        opaque,
        layerFramebuffers: [
          framebuffer(layer, depths[0], gl.DEPTH_ATTACHMENT),
          framebuffer(layer, depths[1], gl.DEPTH_ATTACHMENT),
        ],
        accumFramebuffer: framebuffer(accum, null, 0),
        opaqueFramebuffer: framebuffer(null, opaque, gl.DEPTH_ATTACHMENT),
      };
      gl.bindTexture(gl.TEXTURE_2D, null);
      gl.bindFramebuffer(gl.FRAMEBUFFER, null);
      return targets;
    } catch {
      gl.bindTexture(gl.TEXTURE_2D, null);
      gl.bindFramebuffer(gl.FRAMEBUFFER, null);
      for (const created of textures) gl.deleteTexture(created);
      for (const created of framebuffers) gl.deleteFramebuffer(created);
      return null;
    }
  }
  //=============================================================================
  private releaseTargets(): void {
    const targets = this.targets;
    if (!targets) return;
    for (const created of targets.textures) this.gl.deleteTexture(created);
    for (const created of targets.framebuffers) this.gl.deleteFramebuffer(created);
    this.targets = null;
  }
}
//=============================================================================
