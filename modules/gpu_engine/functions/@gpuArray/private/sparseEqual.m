%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tf = sparseEqual(values)
  % isequal with a sparse operand: two sparse matrices are equal when their difference has no
  % entry (a NaN gives an entry); a sparse and a dense one are compared in dense form
  tf = true;
  a = values{1};
  for k = 2:numel(values)
    b = values{k};
    if ~isequal(size(a), size(b)) || ~(isnumeric(b) || islogical(b))
      tf = false;
      return
    end
    if issparse(a) && issparse(b)
      tf = nnz(a - b) == 0;
    else
      tf = isequal(full(a), full(b));
    end
    if ~tf
      return
    end
  end
end
%=============================================================================
