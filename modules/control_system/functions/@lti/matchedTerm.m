%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [z, p, k] = matchedTerm(z, p, k, Ts, isDiscretization)
  % poles and zeros mapped by z = exp(s*Ts), with the same gain at low frequency
  z = z(:);
  p = p(:);
  if isDiscretization
    zd = exp(z * Ts);
    pd = exp(p * Ts);
    % all zeros at infinity but one go to z = -1
    zd = [zd; -ones(numel(p) - numel(z) - 1, 1)];
    k = k * lowFrequencyRatio(z, p, zd, pd, Ts);
    z = zd;
    p = pd;
  else
    if any(z == 0) || any(p == 0)
      error('Nelson:control_system:matchedZero', ...
        'The matched method cannot convert poles or zeros at the origin of the z plane.');
    end
    zc = z(abs(z + 1) > 1e-8);
    if any(isNegative(zc)) || any(isNegative(p))
      error('Nelson:control_system:matchedNegative', ...
        'The matched method cannot convert negative real poles or zeros.');
    end
    zc = cleanLogarithm(zc) / Ts;
    pc = cleanLogarithm(p) / Ts;
    k = k / lowFrequencyRatio(zc, pc, z, p, Ts);
    z = zc;
    p = pc;
  end
  k = real(k);
end
%=============================================================================
function res = isNegative(roots)
  res = imag(roots) == 0 & real(roots) < 0;
end
%=============================================================================
function value = cleanLogarithm(roots)
  value = log(roots);
  value(abs(roots - 1) < 1e-8) = 0;
end
%=============================================================================
function ratio = lowFrequencyRatio(z, p, zd, pd, Ts)
  % gain of the discrete-time model for a unit gain of the continuous-time one
  isZeroAtOrigin = z == 0;
  isPoleAtOrigin = p == 0;
  keepZero = true(size(zd));
  keepZero(abs(zd - 1) < 1e-8) = false;
  keepPole = true(size(pd));
  keepPole(abs(pd - 1) < 1e-8) = false;
  ratio = prod(-z(~isZeroAtOrigin)) / prod(-p(~isPoleAtOrigin));
  ratio = ratio * prod(1 - pd(keepPole)) / prod(1 - zd(keepZero));
  ratio = ratio * Ts ^ (nnz(isPoleAtOrigin) - nnz(isZeroAtOrigin));
end
%=============================================================================
