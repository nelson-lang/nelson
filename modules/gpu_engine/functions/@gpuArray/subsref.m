%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function r = subsref(a, s)
  if ~strcmp(s(1).type, '()')
    error('Nelson:gpuArray:invalidIndexing', 'gpuArray: only () indexing is supported.');
  end
  if issparse(a)
    % a block of adjacent rows and columns is taken on the device, any other S(i, j) is a
    % product with selection matrices on the device; linear indexing is done on the host
    t = s(1);
    t.subs = cellfun(@gather, t.subs, 'UniformOutput', false);
    [ok, r1, r2, c1, c2] = sparseBlockRange(a, t.subs);
    if ok
      r = __gpuArray_sparse_block__(a, r1, r2, c1, c2);
    else
      [ok, r] = sparseSelect(a, t.subs);
      if ~ok
        r = gpuArray(subsref(gather(a), t));
      end
    end
    if numel(s) > 1
      r = subsref(r, s(2:end));
    end
    return
  end
  subs = s(1).subs;
  n = numel(subs);
  % A(:) is always a column
  if n == 1 && ischar(subs{1}) && isequal(subs{1}, ':')
    r = reshape(a, [], 1);
    if numel(s) > 1
      r = subsref(r, s(2:end));
    end
    return
  end
  for k = 1:n
    if ischar(subs{k}) && isequal(subs{k}, ':')
      % the last subscript spans the trailing dimensions
      subs{k} = (1:__gpuArray_end__(a, k, n))';
    elseif islogical(subs{k})
      % a mask selects the positions of its true values
      subs{k} = find(subs{k});
    end
  end
  r = __gpuArray_index__(a, subs{:});
  if numel(s) > 1
    r = subsref(r, s(2:end));
  end
end
%=============================================================================
