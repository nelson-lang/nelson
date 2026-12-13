%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tf = hasEmptyValue(values)
  % True when one of the values of the cell array is empty.
  tf = false;
  for k = 1:numel(values)
    value = values{k};
    if isempty(value)
      tf = true;
      return
    end
  end
end
%=============================================================================
