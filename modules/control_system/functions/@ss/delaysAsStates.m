%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = delaysAsStates(sys)
  % discrete-time model whose internal delays are replaced by states
  sys = closeZeroDelays(sys);
  [A, B, C, D, E, delays] = fullMatrices(sys);
  count = numel(delays);
  if count == 0
    return
  end
  [ny, nu] = size(sys);
  n = size(A, 1);
  total = sum(delays);
  shift = zeros(total);
  enter = zeros(total, count);
  leave = zeros(count, total);
  first = 1;
  for k = 1:count
    last = first + delays(k) - 1;
    leave(k, first) = 1;
    enter(last, k) = 1;
    for position = first:last - 1
      shift(position, position + 1) = 1;
    end
    first = last + 1;
  end
  if n == 0
    A = zeros(0, 0);
  end
  u = 1:nu;
  y = 1:ny;
  w = nu + (1:count);
  z = ny + (1:count);
  Ad = [A, B(:, w) * leave; enter * C(z, :), shift + enter * D(z, w) * leave];
  Bd = [B(:, u); enter * D(z, u)];
  Cd = [C(y, :), D(y, w) * leave];
  if ~isempty(E)
    E = blkdiag(E, eye(total));
  end
  sys = withMatrices(sys, Ad, Bd, Cd, D(y, u), E, []);
  sys.StateNameValue = {};
  sys.StatePathValue = {};
  sys.StateUnitValue = {};
end
%=============================================================================
