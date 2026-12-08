%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Turn direction of camorbit/campan: 'x', 'y', 'z' or a nonzero 3-element vector.
function d = camDirection(v)
  d = [];
  if (ischar(v) || isStringScalar(v))
    d = find(strcmpi(char(v), {'x', 'y', 'z'}) == 1);
    if (~isempty(d))
      d = double((1:3) == d);
    end
  elseif (isnumeric(v) && isreal(v) && numel(v) == 3 && all(isfinite(v)) && any(v ~= 0))
    d = double(v(:).');
  end
  if (isempty(d))
    error('Nelson:graphics:invalidCamDirection', 'Direction must be ''x'', ''y'', ''z'' or a 3-element vector.');
  end
end
%=============================================================================
