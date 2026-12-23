%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = undefinedQuotient(sys)
  % the division by a singular gain is a gain without a defined value
  if isa(sys, 'ss') && any(isnan(sys.D(:)))
    [ny, nu] = size(sys);
    sys = withMatrices(sys, [], zeros(0, nu), zeros(ny, 0), NaN(ny, nu), [], []);
    sys.StateNameValue = {};
    sys.StatePathValue = {};
    sys.StateUnitValue = {};
  end
end
%=============================================================================
