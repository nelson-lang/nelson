%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [A, B, C, D, E, delays] = fullMatrices(sys)
  % matrices with consistent sizes, even without state
  % with internal delays, the last inputs are the delayed values of the last outputs
  delays = sys.InternalDelayValue;
  if ~isempty(delays)
    data = sys.DelayForm;
    A = data.A;
    B = data.B;
    C = data.C;
    D = data.D;
    E = data.E;
    return
  end
  [ny, nu] = size(sys);
  A = sys.A;
  B = sys.B;
  C = sys.C;
  D = sys.D;
  E = sys.E;
  if isempty(A)
    A = [];
    B = zeros(0, nu);
    C = zeros(ny, 0);
  end
  if isempty(D)
    D = zeros(ny, nu);
  end
end
%=============================================================================
