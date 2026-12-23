%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = pade(T, N)
  % [num, den] = pade(T, N)
  % [A, B, C, D] = pade(T, N)
  % pade(T, N) plots the step response and the phase of the approximation
  narginchk(1, 2);
  nargoutchk(0, 4);
  if nargin == 1
    N = 1;
  end
  if ~isnumeric(T) || ~isscalar(T) || ~isreal(T) || ~isfinite(T) || T < 0
    error('Nelson:control_system:padeDelay', 'The delay must be a finite positive scalar.');
  end
  if ~isnumeric(N) || ~isscalar(N) || ~isreal(N) || ~isfinite(N) || N < 0 || N ~= round(N)
    error('Nelson:control_system:padeOrder', 'One approximation order per delay expected.');
  end
  T = double(T);
  N = double(N);
  if T == 0 || N == 0
    numerator = 1;
    denominator = 1;
  else
    [numerator, denominator] = padecoef(T, N);
  end
  switch nargout
    case 0
      plotApproximation(T, numerator, denominator);
    case {1, 2}
      varargout = {numerator, denominator};
    otherwise
      [A, B, C, D] = ssdata(ss(tf(numerator, denominator)));
      if isempty(A)
        A = zeros(0, 0);
      end
      varargout = {A, B, C, D};
  end
end
%=============================================================================
function plotApproximation(T, numerator, denominator)
  if T == 0
    T = 1;
  end
  t = linspace(0, 3 * T, 301);
  w = logspace(-1, 1, 200) * pi / T;
  model = tf(numerator, denominator);
  subplot(2, 1, 1);
  plot(t, step(model, t), t, double(t >= T), '--');
  title(_('Step response'));
  subplot(2, 1, 2);
  response = polyval(numerator, 1i * w) ./ polyval(denominator, 1i * w);
  semilogx(w, unwrap(angle(response)) * 180 / pi, w, -w * T * 180 / pi, '--');
  title(_('Phase (deg)'));
end
%=============================================================================
