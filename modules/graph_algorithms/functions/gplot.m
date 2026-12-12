%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [X, Y] = gplot(A, xy, lineSpec)
  % gplot(A, xy) plots the graph of the adjacency matrix A, node k at
  % xy(k, :). [X, Y] = gplot(A, xy) returns the segments (separated by NaN)
  % without plotting.
  narginchk(2, 3);
  if nargin < 3
    lineSpec = '-';
  end
  if ~(isnumeric(A) || islogical(A)) || ndims(A) > 2 || size(A, 1) ~= size(A, 2)
    error('Nelson:graph_algorithms:squareMatrixExpected', _('A must be a square matrix.'));
  end
  if ~(isnumeric(xy) && isreal(xy)) || size(xy, 1) ~= size(A, 1) || size(xy, 2) < 2
    error('Nelson:graph_algorithms:invalidCoordinates', _('xy must have one row per node and two columns.'));
  end
  [i, j] = find(A);
  [~, p] = sort(max(i, j));
  i = i(p);
  j = j(p);
  Xs = [xy(i, 1).'; xy(j, 1).'; NaN(1, numel(i))];
  Ys = [xy(i, 2).'; xy(j, 2).'; NaN(1, numel(i))];
  if nargout > 0
    X = Xs(:);
    Y = Ys(:);
    return
  end
  plot(Xs(:), Ys(:), lineSpec);
end
%=============================================================================
