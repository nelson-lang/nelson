%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function webFigureZoom3d(ax, request)
  % A 3-D zoom narrows the limits of the dimensions it changes, the plot box keeping its
  % size: about the point of the box under the cursor, else about the centre of the limits.
  factor = request.factor;
  if ~isnumeric(factor) || ~isscalar(factor) || ~isreal(factor) || ~isfinite(factor) || factor <= 0
    error('Nelson:graphics:invalidZoomFactor', 'Zoom factor must be a positive real scalar.');
  end
  dimensions = navigationDimensions(ax, 'zoom');
  logarithmic = false(1, 3);
  limits = zeros(3, 2);
  for k = 1:3
    dimension = char('X' + k - 1);
    logarithmic(k) = strcmp(get(ax, [dimension 'Scale']), 'log');
    limits(k, :) = get(ax, [dimension 'Lim']);
  end
  anchor = mean(limits, 2)';
  if isfield(request, 'focusXFrac') && isfield(request, 'focusYFrac') && ~any(logarithmic)
    anchor = focusAnchor(ax, limits, request.focusXFrac, request.focusYFrac, anchor);
  end
  args = {};
  for k = 1:3
    dimension = char('X' + k - 1);
    if ~any(dimensions == lower(dimension))
      continue;
    end
    range = limits(k, :);
    centre = anchor(k);
    if logarithmic(k)
      range = log10(range);
      centre = mean(range);
    end
    range = centre + (range - centre) / factor;
    if logarithmic(k)
      range = 10 .^ range;
    end
    range = nelson.graphics.internal.keepZoomSpan(range);
    args = [args, {[dimension 'Lim'], range, [dimension 'LimMode'], 'manual'}];
  end
  if ~isempty(args)
    set(ax, args{:});
  end
end
%=============================================================================
function anchor = focusAnchor(ax, limits, focusX, focusY, anchor)
  % Point of the box under the cursor, at the depth of its centre: the box fills the axes
  % along the screen extent of its corners, seen in data units scaled by the aspect ratio.
  % An orthographic view with an automatic target only; any other view keeps the centre.
  if ~isnumeric(focusX) || ~isnumeric(focusY) || ~isscalar(focusX) || ~isscalar(focusY) || ...
      ~isfinite(focusX) || ~isfinite(focusY) || strcmp(get(ax, 'Projection'), 'perspective') || ...
      ~strcmp(get(ax, 'CameraTargetMode'), 'auto') || ~strcmp(get(ax, 'CameraViewAngleMode'), 'auto')
    return;
  end
  aspect = get(ax, 'DataAspectRatio');
  position = get(ax, 'CameraPosition');
  target = get(ax, 'CameraTarget');
  up = get(ax, 'CameraUpVector') ./ aspect;
  % a reversed direction is drawn mirrored about the centre of its limits
  centre = mean(limits, 2)';
  reversed = [strcmp(get(ax, 'XDir'), 'reverse'), strcmp(get(ax, 'YDir'), 'reverse'), ...
    strcmp(get(ax, 'ZDir'), 'reverse')];
  position(reversed) = 2 * centre(reversed) - position(reversed);
  target(reversed) = 2 * centre(reversed) - target(reversed);
  up(reversed) = -up(reversed);
  forward = (target - position) ./ aspect;
  if norm(forward) == 0
    return;
  end
  forward = forward / norm(forward);
  right = cross(forward, up);
  if norm(right) == 0
    return;
  end
  right = right / norm(right);
  upward = cross(right, forward);
  corners = [limits(1, [1 1 1 1 2 2 2 2]); limits(2, [1 1 2 2 1 1 2 2]); limits(3, [1 2 1 2 1 2 1 2])]';
  scaled = corners ./ aspect;
  u = scaled * right';
  v = scaled * upward';
  middle = centre ./ aspect;
  focusX = min(max(focusX, 0), 1);
  focusY = min(max(focusY, 0), 1);
  du = min(u) + focusX * (max(u) - min(u)) - middle * right';
  dv = max(v) - focusY * (max(v) - min(v)) - middle * upward';
  point = (middle + du * right + dv * upward) .* aspect;
  point(reversed) = 2 * centre(reversed) - point(reversed);
  anchor = min(max(point, limits(:, 1)'), limits(:, 2)');
end
%=============================================================================
