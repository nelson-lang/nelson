%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = conjugateCoefficients(sys)
  [A, B, C, D, E, delays] = fullMatrices(sys);
  sys = withMatrices(sys, conj(A), conj(B), conj(C), conj(D), conj(E), delays);
end
%=============================================================================
