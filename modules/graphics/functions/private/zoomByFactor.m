%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function zoomByFactor(ax, factor, motion)
  % Zooms the limits of an axes about their centre: a factor above 1 zooms in,
  % below 1 out. A 3-D view zooms its z limits too; Motion keeps a single
  % direction. The view before the first zoom stays the one zoom out restores:
  % from that view with an automatic limit, a zoom out does nothing, and a view
  % within it and the data does not zoom out past them.
  if ~(isreal(factor) && isfinite(factor) && factor > 0)
    warning('Nelson:zoom:noEffect', 'Zoom factor must be a positive finite number: the zoom had no effect.');
    return;
  end
  % a polar axes keeps its range
  if ~isgraphics(ax, 'axes')
    return;
  end
  nelson.graphics.internal.webFigureReferenceView(ax, 'capture');
  [reference, zoomOutLimits] = nelson.graphics.internal.webFigureReference(ax, false);
  dimensions = zoomDimensions(ax, motion);
  % all the limits are read before any is set: with a fixed aspect ratio, setting
  % one already moves the automatic others
  [names, current, values] = zoomedLimits(ax, dimensions, factor);
  if factor < 1
    [values, changed] = boundZoomOut(ax, reference, zoomOutLimits, dimensions, current, values);
    if ~changed
      return;
    end
  end
  for k = 1:numel(dimensions)
    values{k} = nelson.graphics.internal.keepZoomSpan(values{k});
  end
  arguments = [names; values];
  set(ax, arguments{:});
end
%=============================================================================
function dimensions = zoomDimensions(ax, motion)
  switch motion
    case 'horizontal'
      dimensions = 'X';
    case 'vertical'
      dimensions = 'Y';
    otherwise
      dimensions = 'XY';
      if ~isequal(get(ax, 'View'), [0 90])
        dimensions = 'XYZ';
      end
  end
end
%=============================================================================
function [names, current, values] = zoomedLimits(ax, dimensions, factor)
  names = cell(1, numel(dimensions));
  values = cell(1, numel(dimensions));
  current = cell(1, numel(dimensions));
  for k = 1:numel(dimensions)
    names{k} = [dimensions(k), 'Lim'];
    current{k} = get(ax, names{k});
    if strcmp(get(ax, [dimensions(k), 'Scale']), 'log')
      values{k} = 10 .^ centredRange(log10(current{k}), factor);
    else
      values{k} = centredRange(current{k}, factor);
    end
  end
end
%=============================================================================
function [values, changed] = boundZoomOut(ax, reference, zoomOutLimits, dimensions, current, values)
  % At the view of the first zoom, an automatic limit already shows the data: the zoom
  % out does nothing. A view inside that first view and the data zooms out up to them,
  % each end on its own; a view out of them zooms out freely.
  changed = ~atAutomaticReference(ax, reference, dimensions, current);
  if ~changed
    return;
  end
  bounds = zoomOutBounds(ax, zoomOutLimits, dimensions);
  for k = 1:numel(dimensions)
    if (current{k}(1) < bounds{k}(1)) || (current{k}(2) > bounds{k}(2))
      return;
    end
  end
  for k = 1:numel(dimensions)
    values{k} = [max(values{k}(1), bounds{k}(1)), min(values{k}(2), bounds{k}(2))];
  end
  changed = ~isequal(values, current);
end
%=============================================================================
function tf = atAutomaticReference(ax, reference, dimensions, current)
  % the view of the first zoom, unchanged, with an automatic limit
  tf = false;
  for k = 1:numel(dimensions)
    mode = get(ax, [dimensions(k), 'LimMode']);
    if ~isequal(current{k}, reference.([dimensions(k), 'Lim'])) ...
        || ~strcmp(mode, reference.([dimensions(k), 'LimMode']))
      tf = false;
      return;
    end
    tf = tf || strcmp(mode, 'auto');
  end
end
%=============================================================================
function bounds = zoomOutBounds(ax, zoomOutLimits, dimensions)
  % the view of the first zoom, without a fixed data aspect ratio, widened to the data
  dataLimits = get(ax, 'DataLimits');
  bounds = cell(1, numel(dimensions));
  for k = 1:numel(dimensions)
    index = 2 * (double(dimensions(k)) - double('X')) + (1:2);
    bounds{k} = zoomOutLimits(index);
    data = dataLimits(index);
    if all(isfinite(data)) && (data(2) >= data(1))
      bounds{k} = [min(bounds{k}(1), data(1)), max(bounds{k}(2), data(2))];
    end
  end
end
%=============================================================================
function limits = centredRange(limits, factor)
  span = limits(2) - limits(1);
  centre = limits(1) + span / 2;
  half = span / (2 * factor);
  limits = [centre - half, centre + half];
end
%=============================================================================
