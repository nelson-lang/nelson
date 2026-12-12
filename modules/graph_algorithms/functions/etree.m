%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [p, q] = etree(A, type)
  % p = etree(A) elimination tree of the square matrix A, from its upper
  % triangle. type: 'sym' (default), 'lo' (lower triangle), 'col' (tree of
  % A'*A) or 'row' (tree of A*A'). q: postorder of the tree.
  narginchk(1, 2);
  if nargin < 2
    type = 'sym';
  end
  type = nelson.graph_algorithms.internal.optionChoice(type, 'type', {'sym', 'lo', 'col', 'row'});
  if ~(isnumeric(A) || islogical(A)) || ndims(A) > 2
    error('Nelson:graph_algorithms:invalidMatrix', _('A must be a numeric or logical matrix.'));
  end
  if any(strcmp(type, {'sym', 'lo'})) && size(A, 1) ~= size(A, 2)
    error('Nelson:graph_algorithms:squareMatrixExpected', _('A must be a square matrix.'));
  end
  if any(strcmp(type, {'lo', 'row'}))
    A = A.';
  end
  [i, j] = find(A);
  [m, n] = size(A);
  columnTree = any(strcmp(type, {'col', 'row'}));
  if ~columnTree
    keep = i <= j;
    i = i(keep);
    j = j(keep);
  end
  if nargout > 1
    [p, q] = nelson.graph_algorithms.internal.sparse_pattern('etree', m, n, i, j, columnTree);
  else
    p = nelson.graph_algorithms.internal.sparse_pattern('etree', m, n, i, j, columnTree);
  end
end
%=============================================================================
