%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = trimesh(varargin)
  nargoutchk(0, 1);
  narginchk(1, inf);
  args = convertStringToCharArgs(varargin);
  [tri, x, y, z, c, properties] = trimeshArguments(args);
  if isempty(z)
    % without z, each triangle is a closed line in the plane
    corners = tri(:, [1 2 3 1])';
    h = plot(reshape(x(corners), size(corners)), reshape(y(corners), size(corners)), properties{:});
  else
    h = trimeshPatch(tri, x, y, z, c, properties);
  end
  if nargout > 0
    varargout{1} = h;
  end
end
%=============================================================================
function h = trimeshPatch(tri, x, y, z, c, properties)
  ax = newplotTarget(graphicsParentProperty(properties));
  previousNextPlot = ax.NextPlot;
  ax.NextPlot = 'add';
  colors = c;
  if isempty(colors)
    colors = z;
  end
  % the faces take the color of the axes: only the edges show the color data
  h = patch(ax, 'Faces', tri, 'Vertices', [x(:), y(:), z(:)], 'FaceVertexCData', double(colors(:)), ...
    'FaceColor', ax.Color, 'EdgeColor', 'flat', 'CDataMapping', 'scaled', ...
    'FaceLighting', 'none', 'EdgeLighting', 'flat', properties{:});
  ax.NextPlot = previousNextPlot;
  if ~strcmp(previousNextPlot, 'add')
    view(ax, 3);
    grid(ax, 'on');
  end
end
%=============================================================================
function [tri, x, y, z, c, properties] = trimeshArguments(args)
  if isa(args{1}, 'triangulation') || isa(args{1}, 'delaunayTriangulation')
    [tri, x, y, z] = triangulationPoints(args{1});
    c = [];
    rest = args(2:end);
  else
    if numel(args) < 3
      error('Nelson:notEnoughInputs', 'Not enough input arguments.');
    end
    tri = double(args{1});
    x = args{2};
    y = args{3};
    [z, c, rest] = leadingNumbers(args(4:end));
  end
  if mod(numel(rest), 2) ~= 0
    error('Nelson:graphics:nameValuePair', 'Name-value arguments must be paired.');
  end
  properties = rest;
  trimeshCheck(tri, x, y, z, c);
end
%=============================================================================
function [tri, x, y, z] = triangulationPoints(triangulationObject)
  points = triangulationObject.Points;
  if size(points, 2) ~= 3
    error('Nelson:trimesh:twoDimensionalTriangulation', ...
      'A triangulation in the plane is drawn with triplot.');
  end
  tri = double(triangulationObject.ConnectivityList);
  x = points(:, 1);
  y = points(:, 2);
  z = points(:, 3);
end
%=============================================================================
function [z, c, rest] = leadingNumbers(rest)
  % z and c are the numeric arguments before the name-value pairs
  z = [];
  c = [];
  if ~isempty(rest) && isnumeric(rest{1})
    z = rest{1};
    rest = rest(2:end);
  end
  if ~isempty(z) && ~isempty(rest) && isnumeric(rest{1})
    c = rest{1};
    rest = rest(2:end);
  end
end
%=============================================================================
function trimeshCheck(tri, x, y, z, c)
  if size(tri, 2) ~= 3
    error('Nelson:graphics:invalidTriangleConnectivity', 'Triangle connectivity must have three columns.');
  end
  if numel(x) ~= numel(y) || (~isempty(z) && numel(z) ~= numel(x))
    error('Nelson:dimagree:coordinateArraysSize', 'Coordinate arrays must have the same size.');
  end
  if ~isempty(c) && numel(c) ~= numel(x)
    error('Nelson:dimagree:colorDataSizeZ', 'Color data must have the same size as Z.');
  end
  if any(tri(:) < 1) || any(tri(:) > numel(x)) || any(tri(:) ~= fix(tri(:)))
    error('Nelson:graphics:triangleConnectivityContainsInvalid', ...
      'Triangle connectivity contains invalid point indices.');
  end
end
%=============================================================================
