%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = fplot(varargin)
  narginchk(1, 1000);
  nargoutchk(0, 2);
  args = convertStringToCharArgs(varargin);
  [parent, args] = parseParent(args);
  [functions, args] = parseFunctions(args);
  [lineProperties, args] = parseLineSpec(args);
  [range, rangeSet, args] = parseRange(args);
  [moreLineProperties, args] = parseLineSpec(args);
  lineProperties = [lineProperties, moreLineProperties];
  [meshDensity, args] = parseMeshDensity(args, numel(functions));
  [moreLineProperties, args] = parseLineSpec(args);
  lineProperties = [lineProperties, moreLineProperties];
  validateObjectProperties(args, numel(functions) == 2);
  outputOnly = nargout == 2;
  [xData, yData] = fplotSample(functions, range, meshDensity, outputOnly);
  if nargout == 2
    varargout{1} = xData;
    varargout{2} = yData;
    return
  end
  [ax, target] = prepareTarget(parent);
  lineProperties = applyDefaultFunctionLineColor(ax, lineProperties, args);
  if numel(functions) == 1
    rangeProperties = {};
    if rangeSet
      rangeProperties = {'XRange', range};
    end
    h = nelson.graphics.internal.functionline('Parent', target, 'Function', functions{1}, ...
      'DisplayName', graphicsFunctionDisplayName(functions), ...
      rangeProperties{:}, 'MeshDensity', meshDensity, ...
      'XData', xData, 'YData', yData, lineProperties{:}, args{:});
  else
    rangeProperties = {};
    if rangeSet
      rangeProperties = {'TRange', range};
    end
    h = nelson.graphics.internal.parameterizedfunctionline('Parent', target, ...
      'XFunction', functions{1}, 'YFunction', functions{2}, ...
      'DisplayName', graphicsFunctionDisplayName(functions), ...
      rangeProperties{:}, 'MeshDensity', meshDensity, ...
      'XData', xData, 'YData', yData, lineProperties{:}, args{:});
  end
  if isgraphics(ax, 'axes')
    ax.Box = 'on';
    applyFunctionPlotLimitMethods(ax);
    applyFunctionLineAxes(ax, yData, numel(functions) == 1);
  end
  if nargout == 1
    varargout{1} = h;
  end
end
%=============================================================================
function lineProperties = applyDefaultFunctionLineColor(ax, lineProperties, objectProperties)
  % The curve reserves the next series of the axes; without a color (line style) of
  % its own it takes that of the axes order and keeps its mode 'auto'.
  if ~isgraphics(ax, 'axes')
    return
  end
  [lineStyle, marker] = getLineStyleAndUpdateIndex(ax);
  color = getColorAndUpdateIndex(ax);
  if ~hasPropertyName(lineProperties, 'Color') && ~hasPropertyName(objectProperties, 'Color')
    lineProperties = [lineProperties, {'Color', color, 'ColorMode', 'auto'}];
  end
  if ~hasPropertyName(lineProperties, 'LineStyle') && ~hasPropertyName(objectProperties, 'LineStyle')
    lineProperties = [lineProperties, {'LineStyle', lineStyle, 'LineStyleMode', 'auto'}];
    if ~hasPropertyName(lineProperties, 'Marker') && ~hasPropertyName(objectProperties, 'Marker')
      lineProperties = [lineProperties, {'Marker', marker, 'MarkerMode', 'auto'}];
    end
  end
end
%=============================================================================
function tf = hasPropertyName(propertiesList, name)
  tf = false;
  for k = 1:2:numel(propertiesList)
    if (ischar(propertiesList{k}) || isStringScalar(propertiesList{k})) ...
        && strcmpi(char(propertiesList{k}), name)
      tf = true;
      return
    end
  end
end
%=============================================================================
function [parent, args] = parseParent(args)
  parent = [];
  if ~isempty(args) && isscalar(args{1}) && (isgraphics(args{1}, 'axes') || isgraphics(args{1}, 'hggroup'))
    parent = args{1};
    args = args(2:end);
  end
end
%=============================================================================
function [functions, args] = parseFunctions(args)
  if isempty(args)
    error('Nelson:graphics:functionExpected', 'Function expected.');
  end
  if isConstantFunction(args{1})
    functions = args(1);
    args = args(2:end);
    return
  end
  if ~isa(args{1}, 'function_handle')
    error('Nelson:graphics:functionHandleExpected', '%s must be a function handle.', 'Value');
  end
  functions = args(1);
  args = args(2:end);
  if ~isempty(args) && isa(args{1}, 'function_handle')
    functions{2} = args{1};
    args = args(2:end);
  end
  if ~isempty(args) && isa(args{1}, 'function_handle')
    error('Nelson:graphics:tooManyFunctions', 'Too many functions.');
  end
end
%=============================================================================
function tf = isConstantFunction(value)
  tf = isnumeric(value) && isscalar(value) && isreal(value);
end
%=============================================================================
function [range, rangeSet, args] = parseRange(args)
  range = [-5 5];
  rangeSet = false;
  if isempty(args)
    return
  end
  if isnumeric(args{1})
    if ~isreal(args{1}) || ~isequal(size(args{1}), [1 2]) || ...
        any(~isfinite(args{1})) || args{1}(1) >= args{1}(2)
      error('Nelson:fplot:invalidRangeValue', 'Range value must be an increasing real finite 2 element row vector.');
    end
    range = double(args{1});
    rangeSet = true;
    args = args(2:end);
  end
end
%=============================================================================
function [lineProperties, args] = parseLineSpec(args)
  lineProperties = {};
  if isempty(args) || ~(ischar(args{1}) || isStringScalar(args{1}))
    return
  end
  [lineStyle, color, marker, msg] = colstyle(args{1}, 'plot', false);
  if ~isempty(msg)
    return
  end
  args = args(2:end);
  if ~isempty(lineStyle)
    lineProperties = [lineProperties, {'LineStyle', lineStyle}];
  elseif ~isempty(marker)
    lineProperties = [lineProperties, {'LineStyle', 'none'}];
  end
  if ~isempty(color)
    lineProperties = [lineProperties, {'Color', color}];
  end
  if ~isempty(marker)
    lineProperties = [lineProperties, {'Marker', marker}];
  end
end
%=============================================================================
function [meshDensity, args] = parseMeshDensity(args, numberOfFunctions)
  if numberOfFunctions == 1
    meshDensity = 23;
  else
    meshDensity = 15;
  end
  k = 1;
  while k <= numel(args) - 1
    if ~(ischar(args{k}) || isStringScalar(args{k}))
      break
    end
    name = lower(char(args{k}));
    if strcmp(name, 'meshdensity')
      meshDensity = args{k + 1};
      args(k:k + 1) = [];
    else
      k = k + 2;
    end
  end
  if ~isnumeric(meshDensity) || ~isscalar(meshDensity) || ...
      meshDensity < 2 || meshDensity ~= fix(meshDensity) || ~isfinite(meshDensity)
    error('Nelson:graphics:invalidMeshDensity', 'MeshDensity must be a positive integer greater than one.');
  end
end
%=============================================================================
function validateObjectProperties(args, isParameterized)
  if isempty(args)
    return
  end
  if mod(numel(args), 2) ~= 0
    if ischar(args{1}) || isStringScalar(args{1})
      error('Nelson:graphics:invalidParameter', 'Invalid parameter ''%s''.', char(args{1}));
    end
    error('Nelson:graphics:nameValueArgumentsExpected', 'Name-value arguments expected.');
  end
  for k = 1:2:numel(args)
    if ~isFplotPropertyName(args{k}, isParameterized)
      error('Nelson:graphics:invalidParameter', 'Invalid parameter ''%s''.', char(args{k}));
    end
  end
end
%=============================================================================
function tf = isFplotPropertyName(value, isParameterized)
  tf = false;
  if ~(ischar(value) || isStringScalar(value))
    return
  end
  name = char(value);
  if isValidGraphicsProperty('line', name)
    tf = true;
    return
  end
  if isParameterized
    names = {'MeshDensity', 'TRange', 'TRangeMode', 'XFunction', 'YFunction'};
  else
    names = {'Function', 'MeshDensity', 'XRange', 'XRangeMode'};
  end
  tf = any(strcmpi(name, names));
end
%=============================================================================
function [ax, target] = prepareTarget(parent)
  if isempty(parent)
    ax = newplot();
    target = ax;
  elseif isgraphics(parent, 'axes')
    ax = newplot(parent);
    target = ax;
  else
    target = parent;
    ax = ancestor(parent, 'axes');
  end
end
%=============================================================================
function applyFunctionLineAxes(ax, yData, isSingleFunction)
  ax.ZLim = [-1 1];
  ax.ZTick = [-1 0 1];
  if ~isSingleFunction
    return
  end
  finiteY = yData(isfinite(yData));
  if isempty(finiteY)
    return
  end
  yLimits = ax.YLim;
  ySpan = abs(diff(yLimits));
  if min(finiteY) >= 0 && yLimits(1) > 0 && yLimits(1) <= 1e-3 * max(1, ySpan)
    ticks = ax.YTick;
    ax.YLim = [0 yLimits(2)];
    if ~isempty(ticks) && ticks(1) > 0
      ax.YTick = [0 ticks];
    end
  end
end
%=============================================================================
