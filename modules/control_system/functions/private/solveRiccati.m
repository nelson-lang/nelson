%=============================================================================
% Copyright (c) 2017 October Daniel Mårtensson (Swedish Embedded Control Systems Toolbox)
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [X, L] = solveRiccati(A, B, Q, R, S, E, isDiscrete)
  % Stabilizing solution of a Riccati equation from its extended pencil
  [X, L, ok] = nelson.linear_algebra.internal.riccati(A, B, Q, R, S, E, isDiscrete);
  if ~ok
    error('Nelson:control_system:riccatiSolveFailure', 'Unable to solve the specified Riccati equation.');
  end
  if all(imag(L) == 0)
    L = real(L);
  end
end
%=============================================================================
