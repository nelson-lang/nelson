%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function limits = dataBounds(h)
  % [xmin xmax ymin ymax zmin zmax] of the lines, patches, surfaces and images in h;
  % an axes counts for the ones it holds, or for its limits when it holds none
  narginchk(0, 1);
  if nargin == 0
    targets = gca();
  else
    targets = h(:);
  end
  if ~all(isgraphics(targets))
    error('Nelson:graphics:invalidHandle', 'Invalid handle.');
  end
  isAxes = arrayfun(@(o) isgraphics(o, 'axes'), targets);
  axesList = targets(isAxes);
  held = arrayfun(@(a) findobj(a), axesList, 'UniformOutput', false);
  objects = [targets(~isAxes); vertcat(held{:})];
  bounds = arrayfun(@objectBounds, objects, 'UniformOutput', false);
  bounds = vertcat(bounds{:});
  limits = [];
  if ~isempty(bounds)
    limits = [min(bounds(:, 1)), max(bounds(:, 2)), min(bounds(:, 3)), ...
      max(bounds(:, 4)), min(bounds(:, 5)), max(bounds(:, 6))];
  elseif ~isempty(axesList)
    ax = axesList(1);
    limits = [get(ax, 'XLim'), get(ax, 'YLim'), get(ax, 'ZLim')];
  end
end
%=============================================================================
function bounds = objectBounds(h)
  switch get(h, 'Type')
    case 'patch'
      bounds = patchBounds(double(get(h, 'Vertices')));
    case {'line', 'surface'}
      bounds = [range(get(h, 'XData')), range(get(h, 'YData')), range(get(h, 'ZData'))];
    case 'image'
      cdata = get(h, 'CData');
      bounds = [pixelEdges(get(h, 'XData'), size(cdata, 2)), ...
        pixelEdges(get(h, 'YData'), size(cdata, 1)), 0, 0];
    otherwise
      bounds = [];
  end
  if isempty(bounds) || any(isnan(bounds))
    bounds = zeros(0, 6);
  end
end
%=============================================================================
function bounds = patchBounds(vertices)
  if size(vertices, 2) < 3
    vertices(:, 3) = 0;
  end
  bounds = [range(vertices(:, 1)), range(vertices(:, 2)), range(vertices(:, 3))];
end
%=============================================================================
function r = range(data)
  % smallest and largest value; NaN is left out, an empty array counts as 0
  values = double(data(:));
  values = values(~isnan(values));
  if isempty(values)
    values = 0;
  end
  r = [min(values), max(values)];
end
%=============================================================================
function edges = pixelEdges(data, count)
  % the image spans half a pixel beyond its first and last centers
  centers = double(data);
  first = min(centers(1), centers(end));
  last = max(centers(1), centers(end));
  step = 1;
  if count > 1
    step = (last - first) / (count - 1);
  end
  edges = [first - step / 2, last + step / 2];
end
%=============================================================================
