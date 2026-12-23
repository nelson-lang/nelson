%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = negateData(sys)
  [A, B, C, D, E, delays] = fullMatrices(sys);
  outputs = 1:size(sys, 1);
  C(outputs, :) = -C(outputs, :);
  D(outputs, :) = -D(outputs, :);
  sys = withMatrices(sys, A, B, C, D, E, delays);
end
%=============================================================================
