%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [ok, r1, r2, c1, c2] = sparseBlockRange(a, subs)
  % S(i, j) with i and j each a colon, a scalar or a contiguous increasing range: the block
  % r1:r2, c1:c2 (an empty range gives r2 = r1 - 1)
  ok = false;
  r1 = 0; r2 = 0; c1 = 0; c2 = 0;
  if numel(subs) ~= 2
    return
  end
  bounds = zeros(2, 2);
  for k = 1:2
    s = subs{k};
    extent = size(a, k);
    if ischar(s) && isequal(s, ':')
      bounds(k, :) = [1, extent];
      continue
    end
    if islogical(s)
      s = find(s);
    end
    if ~isnumeric(s) || ~isreal(s)
      return
    end
    s = double(s(:)');
    if isempty(s)
      bounds(k, :) = [1, 0];
      continue
    end
    if any(s ~= fix(s)) || s(1) < 1 || s(end) > extent || ~isequal(s, s(1):s(end))
      return
    end
    bounds(k, :) = [s(1), s(end)];
  end
  ok = true;
  r1 = bounds(1, 1); r2 = bounds(1, 2);
  c1 = bounds(2, 1); c2 = bounds(2, 2);
end
%=============================================================================
