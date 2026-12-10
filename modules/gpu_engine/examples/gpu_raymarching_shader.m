%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Render an animated 3-D scene with a hand-written WGSL kernel: one GPU thread
% per pixel marches a ray through liquid metaballs above a mirror floor, with
% soft shadows and a reflection. The time of the animation reaches the kernel
% as a constant set with setConstantMemory.
if ~exist('raymarchFigureVisible', 'var')
  raymarchFigureVisible = 'on';
end
if ~exist('raymarchFrames', 'var')
  raymarchFrames = 600;
end
if ~exist('raymarchContinuous', 'var')
  raymarchContinuous = strcmp(raymarchFigureVisible, 'on');
end
if ~exist('raymarchWidth', 'var')
  raymarchWidth = 800;
end
if ~exist('raymarchHeight', 'var')
  raymarchHeight = 480;
end
if ~canUseGPU()
  fprintf('This example needs a compatible GPU device: the scene is drawn by a WGSL kernel.\n');
  return
end

raymarchKernel = parallel.gpu.WGSLKernel(raymarchSource(), 'render');
raymarchPixels = raymarchWidth * raymarchHeight;
% one thread per pixel: 64 threads per workgroup, as many workgroups as needed
raymarchKernel.GridSize = [ceil(raymarchPixels / 64) 1 1];
raymarchImage = zeros(1, 3 * raymarchPixels, 'single', 'gpuArray');

raymarchFigure = figure('Name', 'Ray marching on the GPU', 'NumberTitle', 'off', ...
  'Color', [0 0 0], 'Visible', raymarchFigureVisible, ...
  'Position', [60 60 raymarchWidth + 40 raymarchHeight + 90]);
raymarchAxes = axes('Parent', raymarchFigure, 'Position', [0.02 0.12 0.96 0.86]);
disableDefaultInteractivity(raymarchAxes);
raymarchFrame = raymarchRender(raymarchKernel, raymarchImage, 0, ...
  raymarchWidth, raymarchHeight);
raymarchHandle = image(raymarchAxes, 'CData', raymarchFrame);
axis(raymarchAxes, 'image');
axis(raymarchAxes, 'off');
raymarchText = uicontrol('Parent', raymarchFigure, 'Style', 'text', ...
  'String', 'compiling the kernel...', 'Position', [20 14 raymarchWidth 24], ...
  'HorizontalAlignment', 'left', 'BackgroundColor', [0 0 0], ...
  'ForegroundColor', [0.85 0.9 1], 'FontSize', 11);

raymarchClock = tic();
while isgraphics(raymarchFigure)
  for raymarchIndex = 1:raymarchFrames
    if ~isgraphics(raymarchFigure)
      break
    end
    try
      raymarchStart = tic();
      raymarchFrame = raymarchRender(raymarchKernel, raymarchImage, ...
        toc(raymarchClock), raymarchWidth, raymarchHeight);
      raymarchElapsed = toc(raymarchStart);
      set(raymarchHandle, 'CData', raymarchFrame);
      set(raymarchText, 'String', sprintf( ...
        'WGSL kernel | %d x %d pixels, one thread each | %.1f ms per frame | %.0f Mrays/s', ...
        raymarchWidth, raymarchHeight, 1e3 * raymarchElapsed, ...
        raymarchPixels / raymarchElapsed / 1e6));
      drawnow();
    catch
      % the figure was closed during a frame
      break
    end
  end
  if ~raymarchContinuous
    break
  end
end
%=============================================================================
function frame = raymarchRender(kernel, buffer, time, width, height)
  % the scene constant: time, image size and a padding word (16 bytes)
  setConstantMemory(kernel, 'scene', ...
    [typecast(single(time), 'uint32'), uint32([width height 0])]);
  rgb = feval(kernel, buffer);
  % channels are stored one after the other, each column-major like an image
  frame = double(reshape(gather(rgb), height, width, 3));
end
%=============================================================================
function source = raymarchSource()
  lines = {
  'struct Scene { time : f32, width : u32, height : u32, pad : u32 };'
  '@group(0) @binding(0) var<storage, read_write> rgb : array<f32>;'
  '@group(0) @binding(1) var<uniform> scene : Scene;'
  ''
  'fn smoothMin(a : f32, b : f32, k : f32) -> f32 {'
  '  let h = clamp(0.5 + 0.5 * (b - a) / k, 0.0, 1.0);'
  '  return mix(b, a, h) - k * h * (1.0 - h);'
  '}'
  ''
  '// liquid metal: five spheres that orbit and melt into each other'
  'fn blobs(p : vec3<f32>) -> f32 {'
  '  let t = scene.time;'
  '  var d = length(p - vec3<f32>(0.0, 1.1 + 0.35 * sin(1.3 * t), 0.0)) - 0.75;'
  '  for (var i = 0; i < 4; i = i + 1) {'
  '    let fi = f32(i);'
  '    let a = t * (0.7 + 0.17 * fi) + 1.5708 * fi;'
  '    let c = vec3<f32>(1.35 * cos(a), 1.1 + 0.6 * sin(1.7 * a + fi), 1.35 * sin(a));'
  '    d = smoothMin(d, length(p - c) - 0.42, 0.6);'
  '  }'
  '  return d;'
  '}'
  ''
  '// distance to the scene and material: 0 floor, 1 metal'
  'fn sceneAt(p : vec3<f32>) -> vec2<f32> {'
  '  let b = blobs(p);'
  '  if (b < p.y) { return vec2<f32>(b, 1.0); }'
  '  return vec2<f32>(p.y, 0.0);'
  '}'
  ''
  'fn normalAt(p : vec3<f32>) -> vec3<f32> {'
  '  let e = 0.0015;'
  '  return normalize(vec3<f32>('
  '    sceneAt(p + vec3<f32>(e, 0.0, 0.0)).x - sceneAt(p - vec3<f32>(e, 0.0, 0.0)).x,'
  '    sceneAt(p + vec3<f32>(0.0, e, 0.0)).x - sceneAt(p - vec3<f32>(0.0, e, 0.0)).x,'
  '    sceneAt(p + vec3<f32>(0.0, 0.0, e)).x - sceneAt(p - vec3<f32>(0.0, 0.0, e)).x));'
  '}'
  ''
  'fn march(origin : vec3<f32>, direction : vec3<f32>) -> vec2<f32> {'
  '  var t = 0.0;'
  '  for (var i = 0; i < 110; i = i + 1) {'
  '    let h = sceneAt(origin + direction * t);'
  '    if (h.x < 0.0004 * (1.0 + t)) { return vec2<f32>(t, h.y); }'
  '    t = t + h.x;'
  '    if (t > 45.0) { break; }'
  '  }'
  '  return vec2<f32>(t, -1.0);'
  '}'
  ''
  'fn softShadow(origin : vec3<f32>, direction : vec3<f32>) -> f32 {'
  '  var result = 1.0;'
  '  var t = 0.03;'
  '  for (var i = 0; i < 48; i = i + 1) {'
  '    let h = sceneAt(origin + direction * t).x;'
  '    result = min(result, 12.0 * h / t);'
  '    t = t + clamp(h, 0.02, 0.4);'
  '    if (result < 0.002 || t > 14.0) { break; }'
  '  }'
  '  return clamp(result, 0.0, 1.0);'
  '}'
  ''
  'fn sky(direction : vec3<f32>, sun : vec3<f32>) -> vec3<f32> {'
  '  let horizon = vec3<f32>(1.0, 0.42, 0.22);'
  '  let zenith = vec3<f32>(0.02, 0.03, 0.12);'
  '  var color = mix(horizon, zenith, pow(clamp(1.4 * direction.y + 0.05, 0.0, 1.0), 0.6));'
  '  let glow = max(dot(direction, sun), 0.0);'
  '  color = color + vec3<f32>(1.0, 0.75, 0.45) * (0.35 * pow(glow, 8.0) + 2.0 * pow(glow, 400.0));'
  '  return color;'
  '}'
  ''
  'fn shade(startOrigin : vec3<f32>, startDirection : vec3<f32>) -> vec3<f32> {'
  '  let sun = normalize(vec3<f32>(0.6, 0.45, -0.65));'
  '  var origin = startOrigin;'
  '  var direction = startDirection;'
  '  var color = vec3<f32>(0.0);'
  '  var weight = 1.0;'
  '  for (var bounce = 0; bounce < 3; bounce = bounce + 1) {'
  '    let hit = march(origin, direction);'
  '    if (hit.y < 0.0) {'
  '      color = color + weight * sky(direction, sun);'
  '      break;'
  '    }'
  '    let p = origin + direction * hit.x;'
  '    let n = normalAt(p);'
  '    let diffuse = max(dot(n, sun), 0.0) * softShadow(p + 0.002 * n, sun);'
  '    let specular = pow(max(dot(reflect(direction, n), sun), 0.0), 60.0);'
  '    var base = vec3<f32>(0.0);'
  '    var mirror = 0.0;'
  '    if (hit.y > 0.5) {'
  '      // oil-film colors that shift with the viewing angle and the time'
  '      let film = 0.5 + 0.5 * cos(6.2832 * (vec3<f32>(0.0, 0.33, 0.67) + 0.8 * dot(n, direction) + 0.05 * scene.time));'
  '      base = 0.9 * film * film;'
  '      mirror = 0.55;'
  '    } else {'
  '      let cell = (i32(floor(p.x)) + i32(floor(p.z))) & 1;'
  '      base = select(vec3<f32>(0.8, 0.78, 0.75), vec3<f32>(0.03, 0.03, 0.05), cell == 1);'
  '      mirror = 0.3;'
  '    }'
  '    let lit = base * (0.12 + 1.1 * diffuse) + vec3<f32>(1.0, 0.9, 0.7) * specular * diffuse;'
  '    let fog = exp(-0.006 * hit.x * hit.x);'
  '    color = color + weight * (1.0 - mirror) * mix(sky(direction, sun), lit, fog);'
  '    weight = weight * mirror * fog;'
  '    origin = p + 0.003 * n;'
  '    direction = reflect(direction, n);'
  '  }'
  '  return color;'
  '}'
  ''
  '@compute @workgroup_size(64)'
  'fn render(@builtin(global_invocation_id) id : vec3<u32>) {'
  '  let pixels = scene.width * scene.height;'
  '  if (id.x >= pixels) { return; }'
  '  let row = id.x % scene.height;'
  '  let column = id.x / scene.height;'
  '  let h = f32(scene.height);'
  '  let u = (f32(column) + 0.5 - 0.5 * f32(scene.width)) / h;'
  '  let v = (0.5 * h - f32(row) - 0.5) / h;'
  '  // a camera that circles the scene'
  '  let angle = 0.25 * scene.time;'
  '  let origin = vec3<f32>(5.2 * sin(angle), 2.1 + 0.4 * sin(0.3 * scene.time), 5.2 * cos(angle));'
  '  let forward = normalize(vec3<f32>(0.0, 1.0, 0.0) - origin);'
  '  let right = normalize(cross(forward, vec3<f32>(0.0, 1.0, 0.0)));'
  '  let up = cross(right, forward);'
  '  let direction = normalize(u * right + v * up + 1.7 * forward);'
  '  var color = shade(origin, direction);'
  '  // tone mapping and gamma'
  '  color = vec3<f32>(1.0) - exp(-1.6 * color);'
  '  color = pow(clamp(color, vec3<f32>(0.0), vec3<f32>(1.0)), vec3<f32>(1.0 / 2.2));'
  '  rgb[id.x] = color.x;'
  '  rgb[id.x + pixels] = color.y;'
  '  rgb[id.x + 2u * pixels] = color.z;'
  '}'
  };
  source = strjoin(lines', newline);
end
%=============================================================================
