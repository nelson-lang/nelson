%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [p, q, r, s, cc, rr] = dmperm(A)
  % p = dmperm(A): maximum matching, p(j) is the row matched to column j (0
  % when unmatched). [p, q, r, s, cc, rr] = dmperm(A): Dulmage-Mendelsohn
  % decomposition, A(p, q) is block upper triangular.
  narginchk(1, 1);
  if ~(isnumeric(A) || islogical(A)) || ndims(A) > 2
    error('Nelson:graph_algorithms:invalidMatrix', _('A must be a numeric or logical matrix.'));
  end
  [i, j] = find(A);
  [m, n] = size(A);
  if nargout <= 1
    p = nelson.graph_algorithms.internal.sparse_pattern('matching', m, n, i, j);
    return
  end
  [p, q, r, s, cc, rr] = nelson.graph_algorithms.internal.sparse_pattern('dmperm', m, n, i, j);
end
%=============================================================================
