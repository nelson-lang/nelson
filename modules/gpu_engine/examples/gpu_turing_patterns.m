%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Grow Turing patterns with the Gray-Scott reaction-diffusion model. The feed
% rate changes from top to bottom and the kill rate from left to right, along
% the edge where patterns are born, so one picture holds spots, stripes, mazes
% and dividing cells side by side.
% Each step is a chain of shifts and element-wise operations on gpuArrays,
% compiled into a few GPU kernels; the speed-up over the CPU is measured on
% the same steps.
if ~exist('turingFigureVisible', 'var')
  turingFigureVisible = 'on';
end
if ~exist('turingFrames', 'var')
  turingFrames = 1500;
end
if ~exist('turingContinuous', 'var')
  turingContinuous = strcmp(turingFigureVisible, 'on');
end
if ~exist('turingUseGpu', 'var')
  turingUseGpu = canUseGPU();
end
if ~exist('turingSize', 'var')
  if turingUseGpu
    turingSize = 640;
  else
    turingSize = 200;
  end
end
if ~exist('turingStepsPerFrame', 'var')
  if turingUseGpu
    turingStepsPerFrame = 40;
  else
    turingStepsPerFrame = 8;
  end
end

% feed rate along the rows; along the columns, the kill rate moves away from
% the edge sqrt(feed) / 2 - feed beyond which every pattern dies
turingFeed = linspace(0.020, 0.070, turingSize).';
turingKill = sqrt(turingFeed) / 2 - turingFeed - linspace(0.0001, 0.0022, turingSize);
[turingU, turingV] = turingSeed(turingSize);

% the same steps on the CPU, once, to show the speed-up
turingCpuSteps = 5;
turingClock = tic();
[turingHostU, turingHostV] = turingAdvance(turingU, turingV, turingFeed, ...
  turingKill, turingCpuSteps);
turingCpuTime = toc(turingClock) / turingCpuSteps;
clear turingHostU turingHostV
turingLabel = 'CPU';
if turingUseGpu
  turingLabel = 'GPU';
  turingU = gpuArray(single(turingU));
  turingV = gpuArray(single(turingV));
  turingFeed = gpuArray(single(turingFeed));
  turingKill = gpuArray(single(turingKill));
end

turingFigure = figure('Name', 'Turing patterns on the GPU', 'NumberTitle', 'off', ...
  'Color', [0 0 0], 'Visible', turingFigureVisible, 'Position', [60 40 820 880]);
turingAxes = axes('Parent', turingFigure, 'Position', [0.02 0.08 0.96 0.9]);
disableDefaultInteractivity(turingAxes);
turingImage = image(turingAxes, 'CData', double(gather(turingV)), ...
  'CDataMapping', 'scaled');
axis(turingAxes, 'image');
axis(turingAxes, 'off');
set(turingAxes, 'CLim', [0 0.45]);
colormap(turingAxes, turingPalette());
turingText = uicontrol('Parent', turingFigure, 'Style', 'text', ...
  'String', '', 'Position', [20 14 780 24], ...
  'HorizontalAlignment', 'left', 'BackgroundColor', [0 0 0], ...
  'ForegroundColor', [0.85 0.9 1], 'FontSize', 11);

turingStep = 0;
while isgraphics(turingFigure)
  for turingFrame = 1:turingFrames
    if ~isgraphics(turingFigure)
      break
    end
    try
      turingClock = tic();
      [turingU, turingV] = turingAdvance(turingU, turingV, turingFeed, ...
        turingKill, turingStepsPerFrame);
      turingPicture = double(gather(turingV));
      turingElapsed = toc(turingClock) / turingStepsPerFrame;
      turingStep = turingStep + turingStepsPerFrame;
      set(turingImage, 'CData', turingPicture);
      set(turingText, 'String', sprintf( ...
        '%s | %d x %d cells | step %d | %.2f ms per step | CPU %.1f ms per step (x%.0f)', ...
        turingLabel, turingSize, turingSize, turingStep, 1e3 * turingElapsed, ...
        1e3 * turingCpuTime, turingCpuTime / turingElapsed));
      drawnow();
    catch
      % the figure was closed during a frame
      break
    end
  end
  if ~turingContinuous || ~isgraphics(turingFigure)
    break
  end
  [turingU, turingV] = turingSeed(turingSize);
  turingStep = 0;
  if turingUseGpu
    turingU = gpuArray(single(turingU));
    turingV = gpuArray(single(turingV));
  end
end
%=============================================================================
function [u, v] = turingAdvance(u, v, feed, kill, steps)
  % Gray-Scott: u + 2 v -> 3 v, u is fed, v is removed; time step 1
  for step = 1:steps
    reaction = u .* v .* v;
    u = u + 0.16 * turingLaplacian(u) - reaction + feed .* (1 - u);
    v = v + 0.08 * turingLaplacian(v) + reaction - (feed + kill) .* v;
  end
end
%=============================================================================
function l = turingLaplacian(a)
  % five-point stencil on a torus
  l = circshift(a, 1, 1) + circshift(a, -1, 1) + circshift(a, 1, 2) ...
    + circshift(a, -1, 2) - 4 * a;
end
%=============================================================================
function [u, v] = turingSeed(n)
  % a calm medium with a few hundred small drops of v
  u = ones(n);
  v = zeros(n);
  drops = round(n * n / 1600);
  for drop = 1:drops
    r = randi(n - 6);
    c = randi(n - 6);
    u(r:r + 5, c:c + 5) = 0.5;
    v(r:r + 5, c:c + 5) = 0.25;
  end
  v = v + 0.02 * rand(n);
end
%=============================================================================
function map = turingPalette()
  % night blue, teal, ivory
  keys = [0 0.02 0.03 0.10; 0.35 0.02 0.30 0.42; 0.65 0.30 0.78 0.74; ...
    0.85 0.93 0.92 0.70; 1 1 0.98 0.92];
  t = linspace(0, 1, 256).';
  map = [interp1(keys(:, 1), keys(:, 2), t), interp1(keys(:, 1), keys(:, 3), t), ...
    interp1(keys(:, 1), keys(:, 4), t)];
end
%=============================================================================
