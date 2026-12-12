%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function fontsize(varargin)
  narginchk(1, 3);
  [targets, args] = fontTargets(varargin);
  objects = fontObjects(targets, 'FontSize');
  if ~isempty(args) && isnumeric(args{1})
    fontSizeSet(objects, args{1}, args(2:end));
    return
  end
  factor = fontSizeFactor(args);
  if isempty(factor)
    fontSizeDefault(objects);
  else
    fontSizeScale(objects, factor);
  end
end
%=============================================================================
function factor = fontSizeFactor(args)
  % the factor of 'increase', 'decrease' or 'scale'; empty for 'default'
  options = {'increase', 'decrease', 'default', 'scale'};
  if isempty(args) || ~ischar(args{1}) || ~any(strcmpi(args{1}, options))
    error('Nelson:fontsize:invalidOption', ...
      'Option must be one of the following: ''increase'', ''decrease'', ''default'', ''scale''.');
  end
  factors = {1.1, 1 / 1.1, [], []};
  factor = factors{strcmpi(args{1}, options)};
  if strcmpi(args{1}, 'scale')
    if numel(args) ~= 2 || ~isPositiveScalar(args{2})
      error('Nelson:fontsize:invalidScale', 'Scale factor must be a positive number.');
    end
    factor = double(args{2});
  end
end
%=============================================================================
function [targets, args] = fontTargets(args)
  % the objects come first; without them, the current figure
  args = convertStringToCharArgs(args);
  if isnumeric(args{1}) && ~all(isgraphics(args{1}(:)))
    targets = gcf();
    return
  end
  if ~ischar(args{1})
    targets = args{1};
    args = args(2:end);
    if isempty(targets) || ~all(isgraphics(targets(:)))
      error('Nelson:fontsize:invalidObject', 'First argument must be graphics objects.');
    end
  else
    targets = gcf();
  end
end
%=============================================================================
function fontSizeSet(objects, value, rest)
  if isempty(rest)
    error('Nelson:fontsize:missingUnits', 'Specify font size units.');
  end
  if ~isPositiveScalar(value)
    error('Nelson:fontsize:invalidSize', 'Value must be positive.');
  end
  units = rest{1};
  if numel(rest) > 1 || ~(ischar(units) && any(strcmpi(units, {'points', 'pixels'})))
    error('Nelson:fontsize:invalidUnits', 'Units must be ''points'' or ''pixels''.');
  end
  units = lower(units);
  ordered = axesFirst(objects);
  for k = 1:numel(ordered)
    h = ordered(k);
    if keepsPoints(h)
      % a colorbar or a legend keeps its size in points
      set(h, 'FontSize', pointsFrom(value, units));
    else
      % units first: a size equal to the converted one is still given in the new units
      set(h, 'FontUnits', units);
      set(h, 'FontSize', value);
    end
  end
end
%=============================================================================
function fontSizeScale(objects, factor)
  % sizes are read first: a new axes size resets its title and labels, scaled after it
  ordered = axesFirst(objects);
  sizes = arrayfun(@(h) get(h, 'FontSize'), ordered);
  follows = arrayfun(@followsAxes, ordered);
  for k = 1:numel(ordered)
    if ~follows(k)
      set(ordered(k), 'FontSize', roundedFontSize(sizes(k) * factor));
    end
  end
end
%=============================================================================
function ordered = axesFirst(objects)
  isAxes = arrayfun(@(h) isprop(h, 'TitleFontSizeMultiplier'), objects);
  ordered = [objects(isAxes); objects(~isAxes)];
end
%=============================================================================
function fontSizeDefault(objects)
  % axes first: their title and labels are computed from them
  ordered = axesFirst(objects);
  for k = 1:numel(ordered)
    h = ordered(k);
    value = defaultFontSize(h);
    if ~isempty(value)
      set(h, 'FontSize', value);
    end
    if isprop(h, 'FontSizeMode')
      set(h, 'FontSizeMode', 'auto');
    end
  end
end
%=============================================================================
function value = defaultFontSize(h)
  % empty when the object computes its own size once back in auto mode
  [owner, multiplier] = labelOwner(h);
  value = [];
  if ~isempty(owner)
    value = get(owner, 'FontSize') * multiplier;
  elseif isgraphics(h, 'text')
    value = 10;
  elseif isgraphics(h, 'uicontrol')
    value = 8;
  end
end
%=============================================================================
function tf = followsAxes(h)
  tf = ~isempty(labelOwner(h)) && strcmp(get(h, 'FontSizeMode'), 'auto');
end
%=============================================================================
function [owner, multiplier] = labelOwner(h)
  % the axes whose title, subtitle or label this text is
  owner = [];
  multiplier = 1;
  parent = [];
  if isgraphics(h, 'text')
    parent = get(h, 'Parent');
  end
  if ~(isscalar(parent) && isprop(parent, 'TitleFontSizeMultiplier'))
    return
  end
  names = {'Title', 'Subtitle', 'XLabel', 'YLabel', 'ZLabel'};
  multipliers = {'TitleFontSizeMultiplier', 'TitleFontSizeMultiplier', ...
    'LabelFontSizeMultiplier', 'LabelFontSizeMultiplier', 'LabelFontSizeMultiplier'};
  match = cellfun(@(name) isprop(parent, name) && get(parent, name) == h, names);
  if any(match)
    owner = parent;
    multiplier = get(parent, multipliers{find(match, 1)});
  end
end
%=============================================================================
function tf = keepsPoints(h)
  tf = ~isprop(h, 'FontUnits') || isgraphics(h, 'legend');
end
%=============================================================================
function points = pointsFrom(value, units)
  points = value;
  if strcmp(units, 'pixels')
    points = value * 72 / 96;
  end
end
%=============================================================================
function value = roundedFontSize(value)
  % half points below 10, whole points from 10
  if value < 10
    value = round(value * 2) / 2;
  else
    value = round(value);
  end
end
%=============================================================================
function tf = isPositiveScalar(value)
  tf = isnumeric(value) && isscalar(value) && isreal(value) && isfinite(value) && value > 0;
end
%=============================================================================
