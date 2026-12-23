%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = randomModel(args, Ts)
  % random stable state-space model, or array of models: states, outputs, inputs, array sizes
  for k = 1:numel(args)
    if ~isnumeric(args{k}) || ~isscalar(args{k}) || ~isreal(args{k}) || args{k} < 0 || args{k} ~= fix(args{k})
      error('Nelson:control_system:invalidType', '%s expected.', 'Nonnegative integers');
    end
  end
  counts = [cellfun(@double, args), ones(1, 3 - numel(args))];
  if isempty(args)
    counts(1) = randi(10);
  end
  models = cell([counts(4:end), 1, 1]);
  for k = 1:numel(models)
    models{k} = oneModel(counts(1), counts(2), counts(3), Ts);
  end
  sys = lti.arrayOfModels(models);
end
%=============================================================================
function sys = oneModel(n, ny, nu, Ts)
  A = zeros(n);
  k = 1;
  while k <= n
    if k < n && rand() < 0.27
      A(k:k + 1, k:k + 1) = oscillation(Ts);
      k = k + 2;
    else
      A(k, k) = realPole(Ts);
      k = k + 1;
    end
  end
  if n > 0
    % coordinates with different scales
    [Q, ~] = qr(randn(n));
    [R, ~] = qr(randn(n));
    T = Q * diag(2 .^ randn(n, 1)) * R;
    A = T * A / T;
  end
  % some gains are zero
  B = randn(n, nu) .* (rand(n, nu) < 0.75);
  C = randn(ny, n) .* (rand(ny, n) < 0.75);
  D = randn(ny, nu) .* (rand(ny, nu) < 0.5);
  sys = ss(A, B, C, D, Ts);
end
%=============================================================================
function p = realPole(Ts)
  if Ts == 0
    p = -exp(randn());
  else
    p = 1.9 * rand() - 0.95;
  end
end
%=============================================================================
function block = oscillation(Ts)
  if Ts == 0
    x = -exp(randn());
    y = 2.8 * exp(randn());
  else
    radius = 0.95 * rand();
    x = radius * cos(pi * rand());
    y = sqrt(radius ^ 2 - x ^ 2);
  end
  block = [x, y; -y, x];
end
%=============================================================================
