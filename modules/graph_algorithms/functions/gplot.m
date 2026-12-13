%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = gplot(A, xy, lineSpec)
  % gplot(A, xy) plots the graph of the adjacency matrix A, node k at
  % xy(k, :), and still returns X. [X, Y] = gplot(A, xy) returns the
  % segments (separated by NaN) without plotting. A graph without edges
  % draws nothing and leaves the axes as they are.
  narginchk(2, 3);
  nargoutchk(0, 2);
  if nargin < 3
    lineSpec = '-';
  end
  if ~(isnumeric(A) || islogical(A)) || ndims(A) > 2
    error('Nelson:graph_algorithms:invalidMatrix', _('A must be a numeric or logical matrix.'));
  end
  [i, j] = find(A);
  if ~validCoordinates(xy, max([i; j; 0]))
    error('Nelson:graph_algorithms:invalidCoordinates', ...
      _('xy must be a numeric matrix with at least two columns and a row for each node.'));
  end
  if ~isfloat(xy)
    xy = double(xy);
  end
  [~, p] = sort(max(i, j));
  i = i(p);
  j = j(p);
  % ' and not .': complex coordinates come out conjugated
  Xs = [xy(i, 1)'; xy(j, 1)'; NaN(1, numel(i))];
  Ys = [xy(i, 2)'; xy(j, 2)'; NaN(1, numel(i))];
  X = Xs(:);
  Y = Ys(:);
  if nargout == 0 && ~isempty(X)
    plot(X, Y, lineSpec);
  end
  varargout{1} = X;
  if nargout > 1
    varargout{2} = Y;
  end
end
%=============================================================================
function tf = validCoordinates(xy, lastNode)
  % xy needs two columns and a row for every node that has an edge
  tf = (isnumeric(xy) || islogical(xy)) && ndims(xy) == 2 && size(xy, 2) >= 2 && lastNode <= size(xy, 1);
end
%=============================================================================
