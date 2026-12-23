%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function index = end(sys, position, count)
  if count == 1
    index = numel(sys);
  elseif position < 3
    index = size(sys, position);
  else
    sz = size(lti.modelList(sys));
    sz(end + 1:position - 2) = 1;
    index = sz(position - 2);
    if position == count
      index = prod(sz(position - 2:end));
    end
  end
end
%=============================================================================
