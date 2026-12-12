%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [ok, r] = sparseSelect(a, subs)
  % S(i, j) with any index vectors: P * S * Q, where P picks the rows i and Q the columns j
  % (a sparse matrix with one 1 per row or per column), both products on the device
  ok = false;
  r = [];
  if numel(subs) ~= 2
    return
  end
  picks = cell(1, 2);
  for k = 1:2
    s = subs{k};
    extent = size(a, k);
    if ischar(s) && isequal(s, ':')
      continue
    end
    if islogical(s)
      if numel(s) > extent && any(s(extent + 1:end))
        return
      end
      s = find(s);
    end
    if ~isnumeric(s) || ~isreal(s)
      return
    end
    s = double(s(:)');
    if any(s ~= fix(s)) || any(s < 1) || any(s > extent)
      return
    end
    picks{k} = s;
  end
  r = a;
  if ~isempty(picks{1})
    count = numel(picks{1});
    P = sparse(gpuArray(1:count), gpuArray(picks{1}), ones(1, count, 'single', 'gpuArray'), count, size(a, 1));
    r = P * r;
  elseif ~isequal(subs{1}, ':')
    r = nelson.gpu.internal.sparseBlock(r, 1, 0, 1, size(r, 2));
  end
  if ~isempty(picks{2})
    count = numel(picks{2});
    Q = sparse(gpuArray(picks{2}), gpuArray(1:count), ones(1, count, 'single', 'gpuArray'), size(a, 2), count);
    r = r * Q;
  elseif ~isequal(subs{2}, ':')
    r = nelson.gpu.internal.sparseBlock(r, 1, size(r, 1), 1, 0);
  end
  ok = true;
end
%=============================================================================
