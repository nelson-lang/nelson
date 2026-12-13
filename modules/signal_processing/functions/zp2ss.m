%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = zp2ss(z, p, k)
  % Zero-pole-gain filter parameters to state-space form.
  % [A, B, C, D] = zp2ss(z, p, k)
  narginchk(3, 3);
  nargoutchk(0, 4);
  if ~isnumeric(z) || ~isnumeric(p) || ~isnumeric(k)
    error('Nelson:signal:zp2ss:invalidArguments', 'Zeros, poles and gains must be numeric.');
  end
  if ~isempty(p) && ~isvector(p)
    error('Nelson:signal:zp2ss:invalidPoles', 'Poles must be a vector.');
  end
  p = double(p(:));
  k = double(k(:));
  z = double(z);
  if size(z, 1) == 1 && isscalar(k)
    z = z(:);
  end
  if isempty(z)
    z = zeros(0, max(numel(k), 1));
  end
  if size(z, 2) ~= numel(k)
    error('Nelson:signal:zp2ss:sizeMismatch', ...
      'Zeros must have one column per output and gains one element per output.');
  end

  if isscalar(k)
    [A, B, C, D] = cascadeRealization(z, p, k);
  else
    [A, B, C, D] = singleInputRealization(z, p, k);
  end
  varargout{1} = A;
  if nargout > 1
    varargout{2} = B;
  end
  if nargout > 2
    varargout{3} = C;
  end
  if nargout > 3
    varargout{4} = D;
  end
end
%=============================================================================
function [A, B, C, D] = cascadeRealization(z, p, k)
  % Single output: series connection of first and second order sections, each
  % one in controller canonical form, with real coefficients. The state matrix
  % is block lower triangular, with one diagonal block per section.
  z = z(isfinite(z));
  if numel(z) > numel(p)
    error('Nelson:signal:zp2ss:improper', 'Number of zeros must not exceed the number of poles.');
  end
  z = cplxpair(z);
  p = cplxpair(p);
  zeroCount = numel(z);
  poleCount = numel(p);

  A = zeros(0, 0);
  B = zeros(0, 1);
  C = zeros(1, 0);
  D = 1;

  if mod(poleCount, 2) == 1
    % first order section, with the last real pole (and the last real zero)
    pole = real(p(poleCount));
    poleCount = poleCount - 1;
    if mod(zeroCount, 2) == 1
      zero = real(z(zeroCount));
      zeroCount = zeroCount - 1;
      [A, B, C, D] = series(A, B, C, D, pole, 1, pole - zero, 1);
    else
      [A, B, C, D] = series(A, B, C, D, pole, 1, 1, 0);
    end
  end

  usedZeros = 0;
  for index = 1:2:poleCount
    denominator = real(poly(p(index:index + 1)));
    naturalFrequency = sqrt(abs(p(index) * p(index + 1)));
    if naturalFrequency == 0
      naturalFrequency = 1;
    end
    available = zeroCount - usedZeros;
    if available >= 2
      numerator = real(poly(z(usedZeros + 1:usedZeros + 2)));
      usedZeros = usedZeros + 2;
      c = [numerator(2) - denominator(2), numerator(3) - denominator(3)];
      d = 1;
    elseif available == 1
      usedZeros = usedZeros + 1;
      c = [1, -real(z(usedZeros))];
      d = 0;
    else
      c = [0, 1];
      d = 0;
    end
    % controller canonical form [-a1 -a2; 1 0], [1; 0] of the section, with the
    % second state scaled by the natural frequency of its poles
    a = [-denominator(2), -denominator(3) / naturalFrequency; naturalFrequency, 0];
    b = [1; 0];
    c = [c(1), c(2) / naturalFrequency];
    [A, B, C, D] = series(A, B, C, D, a, b, c, d);
  end

  C = C * k;
  D = D * k;
end
%=============================================================================
function [A, B, C, D] = series(A, B, C, D, a, b, c, d)
  % Appends the section (a, b, c, d) after the system (A, B, C, D).
  stateCount = size(A, 1);
  sectionOrder = size(a, 1);
  A = [A, zeros(stateCount, sectionOrder); b * C, a];
  B = [B; b * D];
  C = [d * C, c];
  D = d * D;
end
%=============================================================================
function [A, B, C, D] = singleInputRealization(z, p, k)
  % Several outputs: controller canonical form of the transfer functions,
  % which share the denominator.
  [numerator, denominator] = zp2tf(z, p, k);
  denominator = reshape(denominator, 1, []);
  order = numel(denominator) - 1;
  outputCount = size(numerator, 1);
  numerator = [zeros(outputCount, order + 1 - size(numerator, 2)), numerator];
  numerator = numerator / denominator(1);
  denominator = denominator / denominator(1);
  D = numerator(:, 1);
  if order == 0
    A = zeros(0, 0);
    B = zeros(0, 1);
    C = zeros(outputCount, 0);
    return
  end
  A = [-denominator(2:end); eye(order - 1, order)];
  B = [1; zeros(order - 1, 1)];
  C = numerator(:, 2:end) - D * denominator(2:end);
end
%=============================================================================
