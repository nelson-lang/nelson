%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = inverseData(sys)
  [A, B, C, D, E, delays] = fullMatrices(sys);
  res = ss();
  res.TsValue = sys.TsValue;
  res.TimeUnitValue = sys.TimeUnitValue;
  m = size(sys, 1);
  n = size(A, 1);
  if isempty(delays) && n == 0
    if rcond(D) < eps || any(isnan(D(:)))
      D = NaN(m);
    else
      D = inv(D);
    end
    res = withMatrices(res, [], zeros(0, m), zeros(m, 0), D, [], []);
    return
  end
  count = numel(delays);
  u = 1:m;
  w = m + (1:count);
  if count > 0 && isNoncausal(A, B(:, u), C(u, :), D(u, u), E)
    error('Nelson:control_system:noncausalInverse', 'The inverse of this model is noncausal, because of its time delays.');
  end
  % the inputs of the model become algebraic states
  if isempty(E)
    E = eye(n);
  end
  if n == 0
    A = zeros(0, 0);
  end
  A = [A, B(:, u); C(u, :), D(u, u)];
  B = [zeros(n, m), B(:, w); -eye(m), D(u, w)];
  C = [zeros(m, n), eye(m); C(w, :), D(w, u)];
  D = blkdiag(zeros(m), D(w, w));
  E = blkdiag(E, zeros(m));
  res = withMatrices(res, A, B, C, D, E, delays);
end
%=============================================================================
function res = isNoncausal(A, B, C, D, E)
  % the part of the model without delay must be invertible
  if ~isempty(A)
    if isempty(E)
      E = eye(size(A, 1));
    end
    point = 1.37 * (1 + norm(A, 1)) + 0.71i;
    D = D + C * ((point * E - A) \ B);
  end
  res = rcond(D) < 1e-14;
end
%=============================================================================
