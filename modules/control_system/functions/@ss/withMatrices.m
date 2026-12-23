%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = withMatrices(sys, A, B, C, D, E, delays)
  % model with the same metadata and new matrices, arranged as in fullMatrices
  delays = reshape(delays, [], 1);
  sys.InternalDelayValue = delays;
  sys.DelayForm = [];
  if ~isempty(delays)
    sys.DelayForm = struct('A', A, 'B', B, 'C', C, 'D', D, 'E', E);
    % the public matrices are those of the model without its internal delays
    [A, B, C, D] = closeDelays(A, B, C, D, numel(delays));
  end
  sys.A = A;
  sys.B = B;
  sys.C = C;
  sys.D = D;
  sys.E = E;
end
%=============================================================================
function [A, B, C, D] = closeDelays(A, B, C, D, count)
  ny = size(D, 1) - count;
  nu = size(D, 2) - count;
  loop = eye(count) - D(ny + 1:end, nu + 1:end);
  if rcond(loop) < eps
    gain = NaN(count);
  else
    gain = inv(loop);
  end
  B2 = B(:, nu + 1:end) * gain;
  D12 = D(1:ny, nu + 1:end) * gain;
  C2 = C(ny + 1:end, :);
  D21 = D(ny + 1:end, 1:nu);
  if ~isempty(A)
    A = A + B2 * C2;
  end
  B = B(:, 1:nu) + B2 * D21;
  C = C(1:ny, :) + D12 * C2;
  D = D(1:ny, 1:nu) + D12 * D21;
end
%=============================================================================
