//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { FigureSurfaceChannel, FigureSurfaceGrid, FigureSurfaceLighting } from '../rpc/types';
import { PEEL_DEPTH_UNIT, PEEL_FRAGMENT_GLSL, PEEL_OPAQUE_UNIT } from './figureDepthPeel';
//=============================================================================
// Draws surfaces from their vertex grid. The arrays live in float textures and the
// vertex shader builds faces, holes, normals and colours from them, so a new Z array
// is one texture upload and a new view is a matrix.
const MAX_LIGHTS = 8;
// Shared GLSL: grid sampling, hole test and per-vertex lighting.
const GRID_COMMON = `
  precision highp float;
  precision highp int;
  uniform highp sampler2D texX;
  uniform highp sampler2D texY;
  uniform highp sampler2D texZ;
  uniform highp sampler2D texC;
  uniform ivec2 gridSize;
  uniform ivec2 colorSize;
  uniform mat4 model;
  uniform mat4 projection;
  uniform int colorMode;
  uniform int lightingMode;
  uniform mat3 normalMatrix;
  uniform vec3 ambient;
  uniform float diffuseStrength;
  uniform float specularStrength;
  uniform float specularExponent;
  uniform float specularReflectance;
  uniform int lightCount;
  uniform vec3 lightValue[${MAX_LIGHTS}];
  uniform vec3 lightColor[${MAX_LIGHTS}];
  uniform int lightLocal[${MAX_LIGHTS}];
  const float HOLE = 1.0e37;
  vec3 gridPoint(int row, int col) {
    ivec2 p = ivec2(col, row);
    return vec3(texelFetch(texX, p, 0).r, texelFetch(texY, p, 0).r, texelFetch(texZ, p, 0).r);
  }
  bool isHole(vec3 p) {
    return p.x > HOLE || p.y > HOLE || p.z > HOLE;
  }
  bool cellIsWhole(int row, int col) {
    if (row < 0 || col < 0 || row >= gridSize.y - 1 || col >= gridSize.x - 1) return false;
    return !isHole(gridPoint(row, col)) && !isHole(gridPoint(row + 1, col)) &&
      !isHole(gridPoint(row, col + 1)) && !isHole(gridPoint(row + 1, col + 1));
  }
  float gridColor(int row, int col) {
    ivec2 p = ivec2(min(col, colorSize.x - 1), min(row, colorSize.y - 1));
    return texelFetch(texC, p, 0).r;
  }
  // A colour that is not a number leaves out what it colours.
  bool colorIsHole(int row, int col) {
    return gridColor(row, col) > HOLE;
  }
  // Central differences over the grid neighbours, clamped on the border.
  vec3 gridNormal(int row, int col) {
    vec3 left = gridPoint(row, max(col - 1, 0));
    vec3 right = gridPoint(row, min(col + 1, gridSize.x - 1));
    vec3 down = gridPoint(max(row - 1, 0), col);
    vec3 up = gridPoint(min(row + 1, gridSize.y - 1), col);
    if (isHole(left) || isHole(right) || isHole(down) || isHole(up) ||
        isHole(gridPoint(row, col))) {
      return vec3(0.0, 0.0, 1.0);
    }
    vec3 n = cross(right - left, up - down);
    float len = length(n);
    return len > 0.0 ? n / len : vec3(0.0, 0.0, 1.0);
  }
  // Ambient plus Lambert diffuse and Phong specular per light, two-sided.
  void lightVertex(vec3 position, vec3 normal, out vec3 light, out vec3 specular) {
    vec3 eye = (model * vec4(position, 1.0)).xyz;
    vec3 n = normalize(normalMatrix * normal);
    vec3 view = normalize(-eye);
    if (dot(n, view) < 0.0) n = -n;
    light = ambient;
    specular = vec3(0.0);
    for (int k = 0; k < ${MAX_LIGHTS}; k++) {
      if (k >= lightCount) break;
      vec3 direction = lightLocal[k] == 1 ? normalize(lightValue[k] - eye) : lightValue[k];
      float diffuse = max(0.0, dot(n, direction));
      light += diffuseStrength * diffuse * lightColor[k];
      if (diffuse > 0.0 && specularStrength > 0.0) {
        vec3 reflected = normalize(2.0 * diffuse * n - direction);
        float s = pow(max(0.0, dot(reflected, view)), specularExponent) *
          specularStrength * specularReflectance;
        specular += s * lightColor[k];
      }
    }
  }
`;
// Shared GLSL: colormap lookup, clip to the axes box and lighting of a fragment.
const GRID_SHADE = `
  precision highp float;
  precision highp int;
  uniform highp sampler2D colormap;
  uniform highp sampler2D faceImage;
  uniform int colormapCount;
  // 0 plain, 1 one colour per cell, 2 one per vertex, 3 an image over the faces.
  uniform int colorMode;
  uniform vec4 plainColor;
  uniform vec2 clim;
  uniform float colorOffset;
  uniform int directMapping;
  uniform int colorIsFloat;
  uniform int lightingMode;
  uniform int clipEnabled;
  uniform vec3 clipMin;
  uniform vec3 clipMax;
  in float vColor;
  in vec3 vLight;
  in vec3 vSpecular;
  // Sampled inside the face, so a covered sample of a pixel is never clipped away.
  centroid in vec3 vData;
  in vec2 vImage;
  vec4 shade() {
    if (clipEnabled == 1 &&
        (any(lessThan(vData, clipMin)) || any(greaterThan(vData, clipMax)))) {
      discard;
    }
    vec3 rgb = plainColor.rgb;
    if (colorMode == 3) {
      rgb *= texture(faceImage, vImage).rgb;
    } else if (colorMode != 0) {
      float index = 0.0;
      if (vColor < 1.0e37) {
        float value = vColor + colorOffset;
        if (directMapping == 1) {
          index = colorIsFloat == 1 ? value - 1.0 : value;
        } else if (clim.y - clim.x > 1.0e-30) {
          index = (value - clim.x) / (clim.y - clim.x) * float(colormapCount);
        }
      }
      int entry = int(clamp(floor(index), 0.0, float(colormapCount - 1)));
      rgb = texelFetch(colormap, ivec2(entry, 0), 0).rgb;
    }
    if (lightingMode != 0) rgb = min(vec3(1.0), rgb * vLight + vSpecular);
    return vec4(rgb, plainColor.a);
  }
`;
const FILL_VERTEX = `#version 300 es
  ${GRID_COMMON}
  out float vColor;
  out vec3 vLight;
  out vec3 vSpecular;
  centroid out vec3 vData;
  out vec2 vImage;
  // Two triangles per cell, cut along the v10-v01 diagonal: (v00, v10, v01) and
  // (v10, v11, v01).
  const ivec2 CORNERS[6] = ivec2[6](
    ivec2(0, 0), ivec2(1, 0), ivec2(0, 1), ivec2(1, 0), ivec2(1, 1), ivec2(0, 1));
  void main() {
    int cellsPerRow = gridSize.x - 1;
    int cell = gl_VertexID / 6;
    int row = cell / cellsPerRow;
    int col = cell - row * cellsPerRow;
    ivec2 corner = CORNERS[gl_VertexID - cell * 6];
    vLight = vec3(1.0);
    vSpecular = vec3(0.0);
    vColor = 0.0;
    vData = vec3(0.0);
    vImage = vec2(0.0);
    // A flat cell takes out its own colour; an interpolated one any of its corners.
    bool colorHole = colorMode == 1 ? colorIsHole(row, col)
      : colorMode == 2 && (colorIsHole(row, col) || colorIsHole(row + 1, col) ||
        colorIsHole(row, col + 1) || colorIsHole(row + 1, col + 1));
    if (!cellIsWhole(row, col) || colorHole) {
      gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
      return;
    }
    int vRow = row + corner.x;
    int vCol = col + corner.y;
    vec3 position = gridPoint(vRow, vCol);
    // Flat colour and flat lighting take the first corner of the cell for every vertex.
    if (colorMode == 1) vColor = gridColor(row, col);
    else if (colorMode == 2) vColor = gridColor(vRow, vCol);
    if (lightingMode == 1) {
      lightVertex(gridPoint(row, col), gridNormal(row, col), vLight, vSpecular);
    } else if (lightingMode == 2) {
      lightVertex(position, gridNormal(vRow, vCol), vLight, vSpecular);
    }
    vData = position;
    // The face image spans the grid: its first row and column lie on the first vertices.
    vImage = vec2(float(vCol) / float(gridSize.x - 1), float(vRow) / float(gridSize.y - 1));
    gl_Position = projection * model * vec4(position, 1.0);
  }`;
const FILL_FRAGMENT = `#version 300 es
  ${GRID_SHADE}
  ${PEEL_FRAGMENT_GLSL}
  out vec4 color;
  void main() {
    peelTest();
    color = shade();
  }`;
const LINE_VERTEX = `#version 300 es
  ${GRID_COMMON}
  layout(location=0) in vec2 corner;
  uniform int direction;
  uniform vec2 viewportSize;
  uniform float lineWidth;
  out float edge;
  out float along;
  out vec2 vImage;
  out float vColor;
  out vec3 vLight;
  out vec3 vSpecular;
  centroid out vec3 vData;
  void main() {
    // direction 0 runs along the rows index, direction 1 along the columns index.
    int perLine = direction == 0 ? gridSize.y - 1 : gridSize.x - 1;
    int lineIndex = gl_InstanceID / perLine;
    int stepIndex = gl_InstanceID - lineIndex * perLine;
    int row0 = direction == 0 ? stepIndex : lineIndex;
    int col0 = direction == 0 ? lineIndex : stepIndex;
    int row1 = direction == 0 ? row0 + 1 : row0;
    int col1 = direction == 0 ? col0 : col0 + 1;
    vLight = vec3(1.0);
    vSpecular = vec3(0.0);
    vColor = 0.0;
    vData = vec3(0.0);
    vImage = vec2(0.0);
    edge = 0.0;
    along = 0.0;
    // An edge is drawn when one of the two cells it borders is whole.
    bool bordered = direction == 0
      ? (cellIsWhole(row0, col0 - 1) || cellIsWhole(row0, col0))
      : (cellIsWhole(row0 - 1, col0) || cellIsWhole(row0, col0));
    // A flat edge takes out the colour of its start; an interpolated one either end.
    bool colorHole = colorMode == 1 ? colorIsHole(row0, col0)
      : colorMode == 2 && (colorIsHole(row0, col0) || colorIsHole(row1, col1));
    if (!bordered || colorHole) {
      gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
      return;
    }
    bool atEnd = corner.x > 0.5;
    vec3 start = gridPoint(row0, col0);
    vec3 finish = gridPoint(row1, col1);
    vec4 startClip = projection * model * vec4(start, 1.0);
    vec4 endClip = projection * model * vec4(finish, 1.0);
    vec4 clip = atEnd ? endClip : startClip;
    vec2 deltaPixels = (endClip.xy / endClip.w - startClip.xy / startClip.w) * viewportSize * 0.5;
    float lengthPixels = max(length(deltaPixels), 0.0001);
    vec2 normalPixels = vec2(-deltaPixels.y, deltaPixels.x) / lengthPixels;
    // A line is at least one pixel wide, as on the 2-D canvas.
    float halfWidth = max(lineWidth, 1.0) * 0.5;
    float extent = halfWidth + 0.5;
    clip.xy += normalPixels * corner.y * extent * 2.0 / viewportSize * clip.w;
    clip.z -= 0.00002 * clip.w;
    gl_Position = clip;
    edge = corner.y * extent;
    along = corner.x * lengthPixels;
    int vRow = atEnd ? row1 : row0;
    int vCol = atEnd ? col1 : col0;
    if (colorMode == 1) vColor = gridColor(row0, col0);
    else if (colorMode == 2) vColor = gridColor(vRow, vCol);
    if (lightingMode == 1) {
      lightVertex(start, gridNormal(row0, col0), vLight, vSpecular);
    } else if (lightingMode == 2) {
      lightVertex(atEnd ? finish : start, gridNormal(vRow, vCol), vLight, vSpecular);
    }
    vData = atEnd ? finish : start;
  }`;
const LINE_FRAGMENT = `#version 300 es
  ${GRID_SHADE}
  uniform float lineWidth;
  // Dash lengths in device pixels (on, off, on, off); all zero for solid edges.
  uniform vec4 dash;
  in float edge;
  in float along;
  out vec4 color;
  void main() {
    float period = dash.x + dash.y + dash.z + dash.w;
    if (period > 0.0) {
      // Each cell edge starts its own pattern.
      float t = mod(along, period);
      bool on = t < dash.x || (t >= dash.x + dash.y && t < dash.x + dash.y + dash.z);
      if (!on) discard;
    }
    vec4 shaded = shade();
    float halfWidth = max(lineWidth, 1.0) * 0.5;
    // One pixel of ramp centred on the edge: the area covered is the line width.
    float coverage = clamp(halfWidth + 0.5 - abs(edge), 0.0, 1.0);
    color = vec4(shaded.rgb, shaded.a * coverage);
  }`;
//=============================================================================
const UNIFORM_NAMES = [
  'texX',
  'texY',
  'texZ',
  'texC',
  'colormap',
  'faceImage',
  'gridSize',
  'colorSize',
  'model',
  'projection',
  'colorMode',
  'lightingMode',
  'normalMatrix',
  'ambient',
  'diffuseStrength',
  'specularStrength',
  'specularExponent',
  'specularReflectance',
  'lightCount',
  'lightValue',
  'lightColor',
  'lightLocal',
  'colormapCount',
  'plainColor',
  'clim',
  'colorOffset',
  'directMapping',
  'colorIsFloat',
  'clipEnabled',
  'clipMin',
  'clipMax',
  'direction',
  'viewportSize',
  'lineWidth',
  'dash',
  'peelMode',
  'peelDepth',
  'peelOpaque',
] as const;
type UniformName = (typeof UNIFORM_NAMES)[number];
type GridProgram = {
  program: WebGLProgram;
  uniforms: Partial<Record<UniformName, WebGLUniformLocation>>;
};
type GridTexture = { texture: WebGLTexture; revision: string };
// The textures of a grid, and the element order its faces are drawn in when sorted.
type GridResource = {
  textures: Map<string, GridTexture>;
  orderVao?: WebGLVertexArrayObject;
  orderBuffer?: WebGLBuffer;
};
export type PreparedGridLighting = {
  normalMatrix: Float32Array;
  ambient: [number, number, number];
  lightValues: Float32Array;
  lightColors: Float32Array;
  lightLocal: Int32Array;
  lightCount: number;
};
//=============================================================================
// Eye-space light data for a view: directions of far lights, positions of local ones,
// and the inverse-transpose of the model matrix for the normals.
export function prepareGridLighting(
  model: ArrayLike<number>,
  lighting: FigureSurfaceLighting
): PreparedGridLighting {
  const a00 = model[0];
  const a01 = model[4];
  const a02 = model[8];
  const a10 = model[1];
  const a11 = model[5];
  const a12 = model[9];
  const a20 = model[2];
  const a21 = model[6];
  const a22 = model[10];
  const c00 = a11 * a22 - a12 * a21;
  const c01 = a12 * a20 - a10 * a22;
  const c02 = a10 * a21 - a11 * a20;
  const c10 = a02 * a21 - a01 * a22;
  const c11 = a00 * a22 - a02 * a20;
  const c12 = a01 * a20 - a00 * a21;
  const c20 = a01 * a12 - a02 * a11;
  const c21 = a02 * a10 - a00 * a12;
  const c22 = a00 * a11 - a01 * a10;
  const determinant = a00 * c00 + a01 * c01 + a02 * c02;
  const usable = Number.isFinite(determinant) && Math.abs(determinant) > 1e-15;
  const rows = usable
    ? [c00, c01, c02, c10, c11, c12, c20, c21, c22].map((value) => value / determinant)
    : [a00, a01, a02, a10, a11, a12, a20, a21, a22];
  // The uniform is column-major, the rows above are row-major.
  const normalMatrix = new Float32Array([
    rows[0],
    rows[3],
    rows[6],
    rows[1],
    rows[4],
    rows[7],
    rows[2],
    rows[5],
    rows[8],
  ]);
  const unit = (x: number, y: number, z: number): [number, number, number] => {
    const norm = Math.hypot(x, y, z);
    return Number.isFinite(norm) && norm > 0 ? [x / norm, y / norm, z / norm] : [0, 0, 1];
  };
  const axisX = unit(model[0], model[1], model[2]);
  const axisY = unit(model[4], model[5], model[6]);
  const axisZ = unit(model[8], model[9], model[10]);
  const lightCount = Math.min(MAX_LIGHTS, lighting.lights.length);
  const lightValues = new Float32Array(MAX_LIGHTS * 3);
  const lightColors = new Float32Array(MAX_LIGHTS * 3);
  const lightLocal = new Int32Array(MAX_LIGHTS);
  for (let k = 0; k < lightCount; k++) {
    const light = lighting.lights[k];
    const [x, y, z] = light.position;
    const value = light.local
      ? [
          model[0] * x + model[4] * y + model[8] * z + model[12],
          model[1] * x + model[5] * y + model[9] * z + model[13],
          model[2] * x + model[6] * y + model[10] * z + model[14],
        ]
      : unit(
          axisX[0] * x + axisY[0] * y + axisZ[0] * z,
          axisX[1] * x + axisY[1] * y + axisZ[1] * z,
          axisX[2] * x + axisY[2] * y + axisZ[2] * z
        );
    lightValues.set(value, k * 3);
    lightColors.set(light.color.slice(0, 3), k * 3);
    lightLocal[k] = light.local ? 1 : 0;
  }
  const strength = lighting.ambient;
  return {
    normalMatrix,
    ambient: [
      strength * lighting.ambientColor[0],
      strength * lighting.ambientColor[1],
      strength * lighting.ambientColor[2],
    ],
    lightValues,
    lightColors,
    lightLocal,
    lightCount,
  };
}
//=============================================================================
const colorModeCode = (mode: FigureSurfaceGrid['faceMode']): number =>
  mode === 'flat' ? 1 : mode === 'interp' ? 2 : 0;
const lightingCode = (mode: FigureSurfaceGrid['faceLighting']): number =>
  mode === 'flat' ? 1 : mode === 'gouraud' ? 2 : 0;
//=============================================================================
export class SurfaceGridPainter {
  private readonly fill: GridProgram;
  private readonly line: GridProgram;
  private readonly emptyVao: WebGLVertexArrayObject;
  private readonly lineVao: WebGLVertexArrayObject;
  private readonly cornerBuffer: WebGLBuffer;
  private readonly placeholder: WebGLTexture;
  private readonly resources = new Map<number, GridResource>();
  // Depth peeling of the faces drawn next: the peelMode value, and the samples per pixel
  // side of the target, which scales the viewports and the edge widths.
  peelMode = 0;
  peelScale = 1;
  constructor(
    private readonly gl: WebGL2RenderingContext,
    link: (vertex: string, fragment: string) => WebGLProgram,
    lineCorners: Float32Array
  ) {
    this.fill = this.describe(link(FILL_VERTEX, FILL_FRAGMENT));
    this.line = this.describe(link(LINE_VERTEX, LINE_FRAGMENT));
    const emptyVao = gl.createVertexArray();
    const lineVao = gl.createVertexArray();
    const cornerBuffer = gl.createBuffer();
    const placeholder = gl.createTexture();
    if (!emptyVao || !lineVao || !cornerBuffer || !placeholder) {
      throw new Error('Cannot allocate WebGL surface grid');
    }
    this.emptyVao = emptyVao;
    this.lineVao = lineVao;
    this.cornerBuffer = cornerBuffer;
    this.placeholder = placeholder;
    gl.bindVertexArray(lineVao);
    gl.bindBuffer(gl.ARRAY_BUFFER, cornerBuffer);
    gl.bufferData(gl.ARRAY_BUFFER, lineCorners, gl.STATIC_DRAW);
    gl.enableVertexAttribArray(0);
    gl.vertexAttribPointer(0, 2, gl.FLOAT, false, 8, 0);
    gl.bindVertexArray(null);
    // Bound to the colour and colormap units of a grid that has a plain colour.
    gl.bindTexture(gl.TEXTURE_2D, placeholder);
    gl.texImage2D(gl.TEXTURE_2D, 0, gl.R32F, 1, 1, 0, gl.RED, gl.FLOAT, new Float32Array([0]));
    this.setNearest();
  }
  //=============================================================================
  private describe(program: WebGLProgram): GridProgram {
    const uniforms: GridProgram['uniforms'] = {};
    for (const name of UNIFORM_NAMES) {
      const location = this.gl.getUniformLocation(program, name);
      if (location !== null) uniforms[name] = location;
    }
    return { program, uniforms };
  }
  //=============================================================================
  private resourceOf(grid: FigureSurfaceGrid): GridResource {
    let resource = this.resources.get(grid.id);
    if (!resource) {
      resource = { textures: new Map() };
      this.resources.set(grid.id, resource);
    }
    return resource;
  }
  //=============================================================================
  private setNearest(): void {
    const gl = this.gl;
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, gl.NEAREST);
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, gl.NEAREST);
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE);
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE);
  }
  //=============================================================================
  // Uploads an array only when its revision is not the one already on the GPU.
  private texture(
    resource: GridResource,
    name: string,
    revision: string,
    upload: () => void
  ): WebGLTexture {
    const gl = this.gl;
    let entry = resource.textures.get(name);
    if (!entry) {
      const texture = gl.createTexture();
      if (!texture) throw new Error('Cannot allocate WebGL surface texture');
      entry = { texture, revision: '' };
      resource.textures.set(name, entry);
    }
    if (entry.revision !== revision) {
      gl.bindTexture(gl.TEXTURE_2D, entry.texture);
      gl.pixelStorei(gl.UNPACK_ALIGNMENT, 1);
      upload();
      this.setNearest();
      entry.revision = revision;
    }
    return entry.texture;
  }
  //=============================================================================
  private channelTexture(
    resource: GridResource,
    name: string,
    channel: FigureSurfaceChannel
  ): WebGLTexture {
    const gl = this.gl;
    return this.texture(resource, name, channel.revision, () => {
      gl.texImage2D(
        gl.TEXTURE_2D,
        0,
        gl.R32F,
        channel.width,
        channel.height,
        0,
        gl.RED,
        gl.FLOAT,
        channel.values ?? null
      );
    });
  }
  //=============================================================================
  // Binds the textures and sets every uniform both programs share.
  private bind(grid: FigureSurfaceGrid, target: GridProgram, isLine: boolean, dpr: number): void {
    const gl = this.gl;
    const u = target.uniforms;
    const resource = this.resourceOf(grid);
    const mode =
      !isLine && grid.texture ? 3 : colorModeCode(isLine ? grid.edgeMode : grid.faceMode);
    const colorChannel = grid.color === 'z' ? grid.z : grid.color;
    const textures = [
      this.channelTexture(resource, 'x', grid.x),
      this.channelTexture(resource, 'y', grid.y),
      this.channelTexture(resource, 'z', grid.z),
      colorChannel && grid.color !== 'z'
        ? this.channelTexture(resource, 'color', colorChannel)
        : null,
      grid.colormap
        ? this.texture(resource, 'colormap', grid.colormap.revision, () => {
            gl.texImage2D(
              gl.TEXTURE_2D,
              0,
              gl.RGBA8,
              grid.colormap!.count,
              1,
              0,
              gl.RGBA,
              gl.UNSIGNED_BYTE,
              grid.colormap!.values ?? null
            );
          })
        : null,
    ];
    textures[3] ??= grid.color === 'z' ? textures[2] : this.placeholder;
    textures[4] ??= this.placeholder;
    textures.push(
      grid.texture
        ? this.texture(resource, 'texture', grid.texture.revision, () => {
            gl.texImage2D(
              gl.TEXTURE_2D,
              0,
              gl.RGBA8,
              grid.texture!.width,
              grid.texture!.height,
              0,
              gl.RGBA,
              gl.UNSIGNED_BYTE,
              grid.texture!.values ?? null
            );
          })
        : this.placeholder
    );
    textures.forEach((texture, unit) => {
      gl.activeTexture(gl.TEXTURE0 + unit);
      gl.bindTexture(gl.TEXTURE_2D, texture);
    });
    gl.activeTexture(gl.TEXTURE0);
    const set1i = (name: UniformName, value: number) => {
      const location = u[name];
      if (location) gl.uniform1i(location, value);
    };
    const set1f = (name: UniformName, value: number) => {
      const location = u[name];
      if (location) gl.uniform1f(location, value);
    };
    set1i('texX', 0);
    set1i('texY', 1);
    set1i('texZ', 2);
    set1i('texC', 3);
    set1i('colormap', 4);
    set1i('faceImage', 5);
    if (u.gridSize) gl.uniform2i(u.gridSize, grid.cols, grid.rows);
    if (u.colorSize) {
      gl.uniform2i(u.colorSize, colorChannel?.width ?? 1, colorChannel?.height ?? 1);
    }
    if (u.model) gl.uniformMatrix4fv(u.model, false, grid.model);
    if (u.projection) gl.uniformMatrix4fv(u.projection, false, grid.projection);
    set1i('colorMode', mode);
    set1i('colormapCount', grid.colormap?.count ?? 1);
    if (u.plainColor) gl.uniform4fv(u.plainColor, isLine ? grid.edgeColor : grid.faceColor);
    if (u.clim) gl.uniform2f(u.clim, grid.clim?.[0] ?? 0, grid.clim?.[1] ?? 1);
    set1f('colorOffset', grid.color === 'z' ? grid.z.offset : 0);
    set1i('directMapping', grid.directMapping ? 1 : 0);
    set1i('colorIsFloat', grid.colorIsFloat === false ? 0 : 1);
    const lighting = lightingCode(isLine ? grid.edgeLighting : grid.faceLighting);
    if (lighting !== 0 && grid.lighting) {
      const prepared = prepareGridLighting(grid.model, grid.lighting);
      set1i('lightingMode', lighting);
      if (u.normalMatrix) gl.uniformMatrix3fv(u.normalMatrix, false, prepared.normalMatrix);
      if (u.ambient) gl.uniform3fv(u.ambient, prepared.ambient);
      set1f('diffuseStrength', grid.lighting.diffuse);
      set1f('specularStrength', grid.lighting.specular);
      set1f('specularExponent', Math.max(0, grid.lighting.exponent));
      set1f('specularReflectance', grid.lighting.reflectance);
      set1i('lightCount', prepared.lightCount);
      if (u.lightValue) gl.uniform3fv(u.lightValue, prepared.lightValues);
      if (u.lightColor) gl.uniform3fv(u.lightColor, prepared.lightColors);
      if (u.lightLocal) gl.uniform1iv(u.lightLocal, prepared.lightLocal);
    } else {
      set1i('lightingMode', 0);
      set1i('lightCount', 0);
    }
    // The clip box is in axes data units; the grid arrays are relative to their origin.
    if (grid.clip && u.clipMin && u.clipMax) {
      const slack = (lo: number, hi: number) => Math.abs(hi - lo) * 1e-6;
      const [xmin, xmax, ymin, ymax, zmin, zmax] = grid.clip;
      const [ox, oy, oz] = grid.origin;
      set1i('clipEnabled', 1);
      gl.uniform3f(
        u.clipMin,
        xmin - ox - slack(xmin, xmax),
        ymin - oy - slack(ymin, ymax),
        zmin - oz - slack(zmin, zmax)
      );
      gl.uniform3f(
        u.clipMax,
        xmax - ox + slack(xmin, xmax),
        ymax - oy + slack(ymin, ymax),
        zmax - oz + slack(zmin, zmax)
      );
    } else {
      set1i('clipEnabled', 0);
    }
    const [x, y, w, h] = grid.viewport;
    const scale = this.peelScale;
    gl.viewport(
      Math.round(x * dpr) * scale,
      Math.round(y * dpr) * scale,
      Math.round(w * dpr) * scale,
      Math.round(h * dpr) * scale
    );
    if (!isLine) {
      set1i('peelMode', this.peelMode);
      set1i('peelDepth', PEEL_DEPTH_UNIT);
      set1i('peelOpaque', PEEL_OPAQUE_UNIT);
    }
    if (isLine) {
      // Edges keep their width in pixels when drawn into a target with more samples.
      const pixel = dpr * scale;
      if (u.viewportSize) gl.uniform2f(u.viewportSize, w * pixel, h * pixel);
      set1f('lineWidth', Math.max(1, grid.lineWidth) * pixel);
      if (u.dash) {
        const dash = grid.edgeDash ?? [];
        gl.uniform4fv(u.dash, [
          (dash[0] ?? 0) * pixel,
          (dash[1] ?? 0) * pixel,
          (dash[2] ?? 0) * pixel,
          (dash[3] ?? 0) * pixel,
        ]);
      }
    }
  }
  //=============================================================================
  // Faces of every grid; the caller has set depth test, blending and polygon offset.
  drawFaces(grids: FigureSurfaceGrid[], dpr: number): void {
    const gl = this.gl;
    const filled = grids.filter((grid) => grid.faceMode !== 'none');
    if (filled.length === 0) return;
    gl.useProgram(this.fill.program);
    gl.bindVertexArray(this.emptyVao);
    for (const grid of filled) {
      this.bind(grid, this.fill, false, dpr);
      gl.drawArrays(gl.TRIANGLES, 0, (grid.rows - 1) * (grid.cols - 1) * 6);
    }
  }
  //=============================================================================
  // Element order of the faces of a grid: vertex numbers as the fill program reads them.
  setFaceOrder(grid: FigureSurfaceGrid, elements: Uint32Array): void {
    const gl = this.gl;
    const resource = this.resourceOf(grid);
    if (!resource.orderVao || !resource.orderBuffer) {
      const orderVao = gl.createVertexArray();
      const orderBuffer = gl.createBuffer();
      if (!orderVao || !orderBuffer) throw new Error('Cannot allocate WebGL surface face order');
      resource.orderVao = orderVao;
      resource.orderBuffer = orderBuffer;
    }
    gl.bindVertexArray(resource.orderVao);
    gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, resource.orderBuffer);
    gl.bufferData(gl.ELEMENT_ARRAY_BUFFER, elements, gl.DYNAMIC_DRAW);
    gl.bindVertexArray(null);
  }
  //=============================================================================
  // A stretch of the faces of a grid in the order setFaceOrder gave, as element counts.
  drawFaceRange(grid: FigureSurfaceGrid, dpr: number, first: number, count: number): void {
    const gl = this.gl;
    const resource = this.resources.get(grid.id);
    if (!resource?.orderVao || grid.faceMode === 'none') return;
    gl.useProgram(this.fill.program);
    this.bind(grid, this.fill, false, dpr);
    gl.bindVertexArray(resource.orderVao);
    gl.drawElements(gl.TRIANGLES, count, gl.UNSIGNED_INT, first * 4);
  }
  //=============================================================================
  // Edges of every grid, as screen-space quads like the mesh line pass.
  drawEdges(grids: FigureSurfaceGrid[], dpr: number): void {
    const gl = this.gl;
    const edged = grids.filter((grid) => grid.edgeMode !== 'none' && grid.lineWidth > 0);
    if (edged.length === 0) return;
    gl.useProgram(this.line.program);
    gl.bindVertexArray(this.lineVao);
    for (const grid of edged) {
      this.bind(grid, this.line, true, dpr);
      const direction = this.line.uniforms.direction;
      if (!direction) continue;
      // 'column' lines run along the rows index, 'row' lines along the columns index.
      if (grid.meshStyle !== 'row') {
        gl.uniform1i(direction, 0);
        gl.drawArraysInstanced(gl.TRIANGLES, 0, 6, grid.cols * (grid.rows - 1));
      }
      if (grid.meshStyle !== 'column') {
        gl.uniform1i(direction, 1);
        gl.drawArraysInstanced(gl.TRIANGLES, 0, 6, grid.rows * (grid.cols - 1));
      }
    }
  }
  //=============================================================================
  // Frees the textures of grids that left the figure.
  sweep(activeIds: Set<number>): void {
    for (const [id, resource] of this.resources) {
      if (activeIds.has(id)) continue;
      for (const entry of resource.textures.values()) this.gl.deleteTexture(entry.texture);
      if (resource.orderVao) this.gl.deleteVertexArray(resource.orderVao);
      if (resource.orderBuffer) this.gl.deleteBuffer(resource.orderBuffer);
      this.resources.delete(id);
    }
  }
  //=============================================================================
  destroy(): void {
    this.sweep(new Set());
    this.gl.deleteTexture(this.placeholder);
    this.gl.deleteBuffer(this.cornerBuffer);
    this.gl.deleteVertexArray(this.emptyVao);
    this.gl.deleteVertexArray(this.lineVao);
    this.gl.deleteProgram(this.fill.program);
    this.gl.deleteProgram(this.line.program);
  }
}
//=============================================================================
