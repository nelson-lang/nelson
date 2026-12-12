%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = tetramesh(varargin)
  nargoutchk(0, 1);
  narginchk(1, inf);
  args = convertStringToCharArgs(varargin);
  [tetrahedra, points, colors, properties] = tetrameshArguments(args);
  ax = newplotTarget(graphicsParentProperty(properties));
  previousNextPlot = ax.NextPlot;
  ax.NextPlot = 'add';
  % each tetrahedron is a patch of its four triangles, all of its color
  sides = [1 2 3; 1 2 4; 1 3 4; 2 3 4];
  faces = reshape(1:12, 3, 4)';
  count = size(tetrahedra, 1);
  h = gobjects(1, count);
  for k = 1:count
    corners = tetrahedra(k, sides');
    h(k) = patch(ax, 'Faces', faces, 'Vertices', points(corners, :), ...
      'FaceVertexCData', repmat(colors(k), 4, 1), 'FaceColor', 'flat', ...
      'EdgeColor', [33 33 33] / 255, 'FaceAlpha', 0.9, 'CDataMapping', 'scaled', properties{:});
  end
  ax.NextPlot = previousNextPlot;
  if ~strcmp(previousNextPlot, 'add')
    view(ax, 3);
    ax.DataAspectRatio = [1 1 1];
  end
  if nargout > 0
    varargout{1} = h;
  end
end
%=============================================================================
function [tetrahedra, points, colors, properties] = tetrameshArguments(args)
  if isa(args{1}, 'triangulation') || isa(args{1}, 'delaunayTriangulation')
    tetrahedra = double(args{1}.ConnectivityList);
    points = args{1}.Points;
    rest = args(2:end);
  else
    if numel(args) < 2
      error('Nelson:notEnoughInputs', 'Not enough input arguments.');
    end
    tetrahedra = double(args{1});
    points = double(args{2});
    rest = args(3:end);
  end
  tetrameshCheck(tetrahedra, points);
  colors = 1:size(tetrahedra, 1);
  if ~isempty(rest) && isnumeric(rest{1})
    colors = double(rest{1}(:)');
    rest = rest(2:end);
    if numel(colors) ~= size(tetrahedra, 1)
      error('Nelson:tetramesh:colorLengthMismatch', ...
        'The number of colors must equal the number of tetrahedra.');
    end
  end
  if mod(numel(rest), 2) ~= 0
    error('Nelson:graphics:nameValuePair', 'Name-value arguments must be paired.');
  end
  properties = rest;
end
%=============================================================================
function tetrameshCheck(tetrahedra, points)
  if size(tetrahedra, 2) ~= 4
    error('Nelson:tetramesh:invalidTetrahedra', 'Tetrahedra must have four columns.');
  end
  if size(points, 2) ~= 3
    error('Nelson:tetramesh:invalidPoints', 'Points must have three columns.');
  end
  if any(tetrahedra(:) < 1) || any(tetrahedra(:) > size(points, 1)) ...
      || any(tetrahedra(:) ~= fix(tetrahedra(:)))
    error('Nelson:tetramesh:invalidIndices', 'Tetrahedra contain invalid point indices.');
  end
end
%=============================================================================
