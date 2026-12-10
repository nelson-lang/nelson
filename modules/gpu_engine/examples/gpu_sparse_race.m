%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% A race between the GPU and the CPU on a sparse linear system. The electric
% potential around charged disks is the solution of a Laplace equation: a
% sparse matrix with five entries per row and hundreds of thousands of rows.
% The same conjugate gradient code runs on a sparse gpuArray and on the host
% sparse matrix; whichever has used less time takes the next iterations, so
% the left picture fills in as fast as the GPU computes and the right one as
% fast as the CPU does.
if ~exist('raceFigureVisible', 'var')
  raceFigureVisible = 'on';
end
if ~exist('raceContinuous', 'var')
  raceContinuous = strcmp(raceFigureVisible, 'on');
end
if ~exist('raceSize', 'var')
  raceSize = 700;
end
if ~exist('raceChunk', 'var')
  raceChunk = 25;
end
if ~exist('raceTolerance', 'var')
  raceTolerance = 1e-4;
end
if ~exist('raceMaxIterations', 'var')
  raceMaxIterations = 6000;
end
raceUseGpu = canUseGPU();
if ~raceUseGpu
  fprintf('No compatible GPU device found: both sides of the race run on the CPU.\n');
end

raceFigure = figure('Name', 'Sparse race: GPU versus CPU', 'NumberTitle', 'off', ...
  'Color', [0.02 0.02 0.04], 'Visible', raceFigureVisible, 'Position', [40 40 1300 900]);
raceAxes = [axes('Parent', raceFigure, 'Position', [0.03 0.35 0.45 0.56]), ...
  axes('Parent', raceFigure, 'Position', [0.52 0.35 0.45 0.56])];
raceCurveAxes = axes('Parent', raceFigure, 'Position', [0.07 0.07 0.9 0.22], ...
  'Color', [0.02 0.02 0.04], 'XColor', [0.7 0.75 0.85], 'YColor', [0.7 0.75 0.85], ...
  'YScale', 'log');
for raceSide = 1:3
  if raceSide < 3
    disableDefaultInteractivity(raceAxes(raceSide));
  else
    disableDefaultInteractivity(raceCurveAxes);
  end
end
xlabel(raceCurveAxes, 'own computing time (s)');
ylabel(raceCurveAxes, 'relative residual');
raceColors = [0.35 0.85 0.55; 1 0.55 0.3];
raceNames = {'GPU', 'CPU'};
if ~raceUseGpu
  raceNames{1} = 'CPU (no GPU)';
end

while isgraphics(raceFigure)
  [raceA, raceB, raceFixed, raceValues] = raceProblem(raceSize);
  raceUnknowns = numel(raceB);
  racePicture = zeros(raceSize);
  racePicture(raceFixed) = raceValues;
  raceState = cell(1, 2);
  for raceSide = 1:2
    if raceSide == 1 && raceUseGpu
      % the device stores the matrix in single precision, as intended here
      raceWarning = warning('query', 'Nelson:gpuArray:doubleToSingle');
      warning('off', 'Nelson:gpuArray:doubleToSingle');
      raceState{raceSide} = raceStart(gpuArray(raceA), gpuArray(single(raceB)));
      warning(raceWarning.state, 'Nelson:gpuArray:doubleToSingle');
    else
      raceState{raceSide} = raceStart(raceA, raceB);
    end
    cla(raceAxes(raceSide));
    raceImages(raceSide) = image(raceAxes(raceSide), 'CData', racePicture, ...
      'CDataMapping', 'scaled');
    axis(raceAxes(raceSide), 'image');
    axis(raceAxes(raceSide), 'off');
    set(raceAxes(raceSide), 'CLim', [-1 1]);
    colormap(raceAxes(raceSide), racePalette());
  end
  cla(raceCurveAxes);
  hold(raceCurveAxes, 'on');
  for raceSide = 1:2
    raceCurves(raceSide) = plot(raceCurveAxes, 0, 1, 'Color', raceColors(raceSide, :), ...
      'LineWidth', 2);
  end
  set(raceCurveAxes, 'YScale', 'log', 'YLim', [raceTolerance / 2, 1.5]);
  raceTitles(raceAxes, raceCurveAxes, raceNames, raceState, raceUnknowns, nnz(raceA), raceColors);
  drawnow();

  % the side that has used less time runs the next chunk of iterations
  while isgraphics(raceFigure) && ~(raceState{1}.done && raceState{2}.done)
    try
      if raceState{2}.done || (~raceState{1}.done && raceState{1}.time <= raceState{2}.time)
        raceSide = 1;
      else
        raceSide = 2;
      end
      raceState{raceSide} = raceIterate(raceState{raceSide}, raceChunk, ...
        raceTolerance, raceMaxIterations);
      racePicture(~raceFixed) = double(gather(raceState{raceSide}.x));
      set(raceImages(raceSide), 'CData', racePicture);
      set(raceCurves(raceSide), 'XData', raceState{raceSide}.times, ...
        'YData', raceState{raceSide}.residuals);
      raceTitles(raceAxes, raceCurveAxes, raceNames, raceState, raceUnknowns, nnz(raceA), raceColors);
      drawnow();
    catch
      % the figure was closed during a chunk
      break
    end
  end
  if ~raceContinuous || ~isgraphics(raceFigure)
    break
  end
  pause(4);
end
%=============================================================================
function state = raceStart(A, b)
  % conjugate gradient from x = 0; the scalars stay where the vectors are,
  % so the GPU side never waits for the host inside a chunk
  state.A = A;
  state.x = zeros(size(b), 'like', b);
  state.r = b;
  state.p = b;
  state.rho = b' * b;
  state.normb = sqrt(double(gather(state.rho)));
  state.iterations = 0;
  state.time = 0;
  state.times = 0;
  state.residuals = 1;
  state.done = false;
end
%=============================================================================
function state = raceIterate(state, count, tolerance, maxIterations)
  clock = tic();
  for k = 1:count
    q = state.A * state.p;
    alpha = state.rho / (state.p' * q);
    state.x = state.x + alpha * state.p;
    state.r = state.r - alpha * q;
    rhoNext = state.r' * state.r;
    state.p = state.r + (rhoNext / state.rho) * state.p;
    state.rho = rhoNext;
  end
  residual = sqrt(double(gather(state.rho))) / state.normb;
  state.time = state.time + toc(clock);
  state.iterations = state.iterations + count;
  state.times(end + 1) = state.time;
  state.residuals(end + 1) = residual;
  state.done = residual <= tolerance || state.iterations >= maxIterations;
end
%=============================================================================
function raceTitles(axesList, curveAxes, names, state, unknowns, nonzeros, colors)
  for side = 1:2
    s = state{side};
    status = sprintf('%d iterations, %.2f s', s.iterations, s.time);
    if s.done
      status = [status, ' - solved'];
    end
    title(axesList(side), sprintf('%s | %s', names{side}, status), ...
      'Color', colors(side, :), 'FontSize', 13);
  end
  verdict = sprintf('%d unknowns, %d nonzeros', unknowns, nonzeros);
  if state{1}.done && state{2}.done
    verdict = sprintf('%s | %s x%.1f faster', verdict, names{1}, state{2}.time / state{1}.time);
  end
  title(curveAxes, verdict, 'Color', [0.9 0.92 1], 'FontSize', 12);
end
%=============================================================================
function [A, b, fixed, values] = raceProblem(n)
  % charged disks at +1 or -1 inside a grounded box; the free cells form
  % the unknowns of a five-point Laplace equation
  [col, row] = meshgrid(1:n, 1:n);
  fixed = false(n);
  values = [];
  potential = zeros(n);
  charges = 7;
  for c = 1:charges
    center = n * (0.15 + 0.7 * rand(1, 2));
    radius = n * (0.03 + 0.05 * rand());
    inside = (row - center(1)) .^ 2 + (col - center(2)) .^ 2 <= radius ^ 2;
    fixed = fixed | inside;
    potential(inside) = 2 * mod(c, 2) - 1;
  end
  values = potential(fixed);
  % number the free cells
  free = ~fixed;
  index = zeros(n);
  index(free) = 1:nnz(free);
  rows = index(free);
  I = rows;
  J = rows;
  V = 4 * ones(numel(rows), 1);
  b = zeros(numel(rows), 1);
  shifts = [1 0; -1 0; 0 1; 0 -1];
  for s = 1:4
    r2 = row(free) + shifts(s, 1);
    c2 = col(free) + shifts(s, 2);
    inBox = r2 >= 1 & r2 <= n & c2 >= 1 & c2 <= n;
    neighbor = zeros(size(r2));
    neighbor(inBox) = r2(inBox) + (c2(inBox) - 1) * n;
    isFree = false(size(r2));
    isFree(inBox) = free(neighbor(inBox));
    I = [I; rows(isFree)];
    J = [J; index(neighbor(isFree))];
    V = [V; -ones(nnz(isFree), 1)];
    % a fixed neighbour moves to the right-hand side
    isFixed = inBox & ~isFree;
    b = b + accumarray(rows(isFixed), potential(neighbor(isFixed)), size(b));
  end
  A = sparse(I, J, V, numel(rows), numel(rows));
end
%=============================================================================
function map = racePalette()
  % blue for -1, red for +1, with light bands every 0.05 that draw the
  % equipotential lines
  t = linspace(0, 1, 512).';
  keys = [0 0.15 0.45 1; 0.5 0.03 0.03 0.06; 1 1 0.35 0.15];
  base = [interp1(keys(:, 1), keys(:, 2), t), interp1(keys(:, 1), keys(:, 3), t), ...
    interp1(keys(:, 1), keys(:, 4), t)];
  band = 0.25 * max(cos(2 * pi * 20 * t), 0) .^ 8;
  map = min(base + band, 1);
end
%=============================================================================
