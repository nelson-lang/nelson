%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function web_figure_navigate_2d(ax, request)
  zooming = strcmp(request.action, 'zoom');
  region = zooming && isfield(request, 'regionXFrac') && isfield(request, 'regionYFrac');
  hasFocus = false;
  if zooming && ~region
    factor = request.factor;
    if ~isnumeric(factor) || ~isscalar(factor) || ~isreal(factor) || ~isfinite(factor) || factor <= 0
      error('Nelson:graphics:invalidZoomFactor', 'Zoom factor must be a positive real scalar.');
    end
    % Optional focal point (fraction of the cursor inside the axes rectangle),
    % so wheel zoom keeps the point under the cursor fixed. Buttons omit it and
    % fall back to zooming about the view centre.
    hasFocus = isfield(request, 'focusXFrac') && isfield(request, 'focusYFrac') && ...
      isnumeric(request.focusXFrac) && isnumeric(request.focusYFrac) && ...
      isscalar(request.focusXFrac) && isscalar(request.focusYFrac) && ...
      isfinite(request.focusXFrac) && isfinite(request.focusYFrac);
  end
  % InteractionOptions: the dimensions a gesture changes, and the outer limits a
  % bounded pan or zoom keeps the view in
  [dimensions, bounded, outerLimits] = navigationOptions(ax, zooming, region, request);
  args = {};
  for k = 1:2
    dimension = char('X' + k - 1);
    if ~any(dimensions == lower(dimension))
      continue;
    end
    limits = get(ax, [dimension 'Lim']);
    logarithmic = strcmp(get(ax, [dimension 'Scale']), 'log');
    outer = outerLimits{k};
    if logarithmic
      limits = log10(limits);
      outer = log10(outer);
    end
    reversed = strcmp(get(ax, [dimension 'Dir']), 'reverse');
    limits = movedLimits(limits, k, request, region, hasFocus, reversed);
    limits = settledLimits(limits, bounded, outer, logarithmic, zooming);
    args = [args, {[dimension 'Lim'], limits, [dimension 'LimMode'], 'manual'}];
  end
  if ~isempty(args)
    set(ax, args{:});
  end
end
%=============================================================================
function limits = movedLimits(limits, k, request, region, hasFocus, reversed)
  % limits of dimension k (1 for x, 2 for y) after a zoom box, a zoom or a pan
  span = limits(2) - limits(1);
  if region
    % Rubber-band box, expressed as fractions of the axes rectangle. X runs
    % left->right (= increasing data), screen Y runs top->bottom so the data
    % fraction is 1 - yFrac; a reversed axis flips the mapping.
    if k == 1
      g = [request.regionXFrac(1), request.regionXFrac(2)];
    else
      g = [1 - request.regionYFrac(1), 1 - request.regionYFrac(2)];
    end
    g = min(max(g, 0), 1);
    if reversed
      g = 1 - g;
    end
    limits = sort([limits(1) + g(1) * span, limits(1) + g(2) * span]);
  elseif strcmp(request.action, 'zoom')
    if hasFocus
      if k == 1
        frac = request.focusXFrac;
      else
        frac = 1 - request.focusYFrac;
      end
      frac = min(max(frac, 0), 1);
      if reversed
        frac = 1 - frac;
      end
      anchor = limits(1) + frac * span;
    else
      anchor = mean(limits);
    end
    limits = anchor + (limits - anchor) / request.factor;
  else
    direction = 1;
    if reversed
      direction = -1;
    end
    offsets = [-request.dxFrac request.dyFrac];
    limits = limits + direction * offsets(k) * span;
  end
end
%=============================================================================
function limits = settledLimits(limits, bounded, outer, logarithmic, zooming)
  % a bounded view kept inside the outer limits, back in data units, and a zoom
  % in kept above its least span
  if bounded && all(isfinite(outer)) && outer(2) > outer(1)
    limits = keepInside(limits, outer);
  end
  if logarithmic
    limits = 10 .^ limits;
  end
  if zooming
    limits = nelson.graphics.internal.keepZoomSpan(limits);
  end
end
%=============================================================================
function [dimensions, bounded, outerLimits] = navigationOptions(ax, zooming, region, request)
  actions = {'pan', 'zoom'};
  dimensions = navigationDimensions(ax, actions{1 + zooming}, region);
  % a drag of a ruler pans that dimension alone
  if isfield(request, 'ruler') && ischar(request.ruler)
    dimensions = dimensions(ismember(dimensions, lower(request.ruler)));
  end
  bounded = false;
  outerLimits = {[0 0], [0 0]};
  try
    options = get(ax, 'InteractionOptions');
    if zooming
      bounded = strcmp(char(options.ZoomLimitsBounded), 'on');
    else
      bounded = strcmp(char(options.PanLimitsBounded), 'on');
    end
    outerLimits = {options.OuterXLimits, options.OuterYLimits};
  catch
    % an axes without these options navigates freely
  end
end
%=============================================================================
function limits = keepInside(limits, outer)
  % a view wider than the outer limits takes them; otherwise it slides back inside
  if limits(2) - limits(1) >= outer(2) - outer(1)
    limits = outer;
  elseif limits(1) < outer(1)
    limits = limits + (outer(1) - limits(1));
  elseif limits(2) > outer(2)
    limits = limits - (limits(2) - outer(2));
  end
end
