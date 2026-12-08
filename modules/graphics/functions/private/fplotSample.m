%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Samples the function (one function) or the parametric curve (two functions)
% drawn by fplot. Called by fplot and by the function lines when their range
% or MeshDensity changes.
function [xData, yData] = fplotSample(functions, range, meshDensity, outputOnly)
  if nargin < 4
    outputOnly = false;
  end
  if ~iscell(functions)
    functions = {functions};
  end
  if numel(functions) == 1
    if outputOnly || isConstantFunction(functions{1}) || range(1) == range(2)
      xData = linspace(range(1), range(2), max(2, 2 * meshDensity - 1));
      yData = evaluateFunction(functions{1}, xData);
    else
      [xData, yData] = sampleFunctionLine(functions{1}, range, meshDensity);
    end
  else
    [xData, yData] = sampleParametric(functions{1}, functions{2}, range, meshDensity);
  end
  xData = xData(:)';
  yData = yData(:)';
  if numel(xData) ~= numel(yData)
    error('Nelson:fplot:invalidFunctionValues', 'Function values must have the same number of elements.');
  end
end
%=============================================================================
function [xData, yData] = sampleParametric(xFunction, yFunction, range, meshDensity)
  % Sample a parametric curve with adaptive refinement: start from a coarse
  % uniform grid in the parameter, then repeatedly bisect the parameter
  % intervals whose midpoint deviates from the straight chord (measured in
  % normalised data coordinates) by more than a tolerance. This concentrates
  % vertices where the curve bends and leaves straight stretches sparse, rather
  % than sampling the parameter uniformly.
  numberOfPoints = max(2, meshDensity + 1);
  tData = linspace(range(1), range(2), numberOfPoints);
  xData = evaluateFunction(xFunction, tData);
  yData = evaluateFunction(yFunction, tData);
  tData = tData(:)';
  xData = xData(:)';
  yData = yData(:)';
  tolerance = 1e-4;
  maxPoints = max(numberOfPoints, 28 * meshDensity + 15);
  for depth = 1:16
    if numel(tData) < 2 || numel(tData) >= maxPoints
      break
    end
    xSpan = max(xData) - min(xData);
    ySpan = max(yData) - min(yData);
    if xSpan == 0, xSpan = 1; end
    if ySpan == 0, ySpan = 1; end
    tMid = 0.5 * (tData(1:end - 1) + tData(2:end));
    xMid = evaluateFunction(xFunction, tMid);
    yMid = evaluateFunction(yFunction, tMid);
    xMid = xMid(:)';
    yMid = yMid(:)';
    xChord = 0.5 * (xData(1:end - 1) + xData(2:end));
    yChord = 0.5 * (yData(1:end - 1) + yData(2:end));
    deviation = sqrt(((xMid - xChord) / xSpan) .^ 2 + ((yMid - yChord) / ySpan) .^ 2);
    refine = deviation > tolerance;
    if ~any(refine)
      break
    end
    [tData, xData, yData] = insertMidpoints(tData, xData, yData, tMid, xMid, yMid, refine);
  end
end
%=============================================================================
function [tOut, xOut, yOut] = insertMidpoints(tData, xData, yData, tMid, xMid, yMid, refine)
  numberOfSegments = numel(tData) - 1;
  numberOfPointsOut = numel(tData) + sum(refine);
  tOut = zeros(1, numberOfPointsOut);
  xOut = zeros(1, numberOfPointsOut);
  yOut = zeros(1, numberOfPointsOut);
  tOut(1) = tData(1);
  xOut(1) = xData(1);
  yOut(1) = yData(1);
  position = 1;
  for k = 1:numberOfSegments
    if refine(k)
      position = position + 1;
      tOut(position) = tMid(k);
      xOut(position) = xMid(k);
      yOut(position) = yMid(k);
    end
    position = position + 1;
    tOut(position) = tData(k + 1);
    xOut(position) = xData(k + 1);
    yOut(position) = yData(k + 1);
  end
end
%=============================================================================
function [xData, yData] = sampleFunctionLine(fun, range, meshDensity)
  % MeshDensity evenly spaced points, one point inside each interval, slightly off
  % its middle so that a periodic function is not sampled in phase, then the two
  % intervals around each vertex where the curve turns by more than 0.1 radian
  % (range and span of the values scaled to 1) are halved, up to 10 times.
  numberOfPoints = max(2, meshDensity);
  base = linspace(range(1), range(2), numberOfPoints);
  offsets = 0.5 + 0.05 * sin(12.9898 * (1:numberOfPoints - 1) + 78.233);
  xData = zeros(1, 2 * numberOfPoints - 1);
  xData(1:2:end) = base;
  xData(2:2:end) = base(1:end - 1) + offsets * (base(2) - base(1));
  yData = evaluateFunction(fun, xData);
  yData = yData(:)';
  turnTolerance = 0.1;
  maxDepth = 10;
  minimumWidth = 2 * abs(base(2) - base(1)) / 2 ^ maxDepth;
  xSpan = range(2) - range(1);
  for depth = 1:maxDepth
    finiteValues = yData(isfinite(yData));
    if numel(xData) < 3 || isempty(finiteValues)
      break
    end
    ySpan = max(finiteValues) - min(finiteValues);
    if ySpan == 0
      break
    end
    xScaled = xData / xSpan;
    yScaled = yData / ySpan;
    dx1 = xScaled(2:end - 1) - xScaled(1:end - 2);
    dy1 = yScaled(2:end - 1) - yScaled(1:end - 2);
    dx2 = xScaled(3:end) - xScaled(2:end - 1);
    dy2 = yScaled(3:end) - yScaled(2:end - 1);
    turn = abs(atan2(dx1 .* dy2 - dy1 .* dx2, dx1 .* dx2 + dy1 .* dy2));
    turning = find(turn > turnTolerance);
    split = false(1, numel(xData) - 1);
    split(turning) = true;
    split(turning + 1) = true;
    split = split & (abs(diff(xData)) > minimumWidth);
    if ~any(split)
      break
    end
    intervals = find(split);
    xMiddle = 0.5 * (xData(intervals) + xData(intervals + 1));
    yMiddle = evaluateFunction(fun, xMiddle);
    [xData, order] = sort([xData, xMiddle]);
    yAll = [yData, yMiddle(:)'];
    yData = yAll(order);
  end
end
%=============================================================================
function values = evaluateFunction(fun, xData)
  if isConstantFunction(fun)
    values = fun + zeros(size(xData));
    return
  end
  try
    values = feval(fun, xData);
  catch
    values = scalarEvaluate(fun, xData);
  end
  if isscalar(values)
    values = values + zeros(size(xData));
  end
  if ~isnumeric(values) || ~isreal(values)
    error('Nelson:graphics:invalidFunctionOutput', 'Function must return real numeric values.');
  end
  if numel(values) ~= numel(xData)
    values = scalarEvaluate(fun, xData);
  end
end
%=============================================================================
function values = scalarEvaluate(fun, xData)
  values = zeros(size(xData));
  for k = 1:numel(xData)
    values(k) = feval(fun, xData(k));
  end
end
%=============================================================================
function tf = isConstantFunction(value)
  tf = isnumeric(value) && isscalar(value) && isreal(value);
end
%=============================================================================
