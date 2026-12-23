%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [num, den] = fitDiscreteTerm(model, Ts, order)
  % discrete-time transfer function closest to a frequency response, in the least squares sense
  % the poles are improved step by step, and each one stays on its side of the unit circle
  model = ss(model);
  hasDelay = ~isempty(model.InternalDelay);
  poles = pole(lti.undelayed(model));
  if ischar(order)
    order = max(numel(poles), hasDelay);
  end
  if order == 0 || (isempty(poles) && ~hasDelay)
    num = real(freqresp(model, 0));
    den = 1;
    return
  end
  [~, position] = sort(abs(poles));
  poles = poles(position(1:min(order, end)));
  % the poles on the imaginary axis are mapped exactly
  isFixed = abs(real(poles)) <= 1e-10 * max(abs(poles), 1 / Ts);
  fixed = real(poly(exp(1i * imag(poles(isFixed)) * Ts)));
  free = real(poly(exp(poles(~isFixed) * Ts)));
  free(end + 1:order - nnz(isFixed) + 1) = 0;

  w = logspace(-2, 0, 1000).' * pi / Ts;
  response = reshape(freqresp(model, w), [], 1);
  delay = exp(-1i * w * Ts);
  isUsable = isfinite(response);
  response = response(isUsable);
  powers = delay(isUsable) .^ (0:order);
  fixedValues = powers(:, 1:numel(fixed)) * fixed.';

  [cost, num, step] = evaluate(free, response, powers, fixedValues);
  outside = nnz(abs(roots(free)) >= 1);
  for iteration = 1:50
    isBetter = false;
    for k = 0:15
      candidate = free + [0, step.'] / 2 ^ k;
      if nnz(abs(roots(candidate)) >= 1) ~= outside
        continue
      end
      [newCost, newNum, newStep] = evaluate(candidate, response, powers, fixedValues);
      if newCost < cost
        isBetter = true;
        break
      end
    end
    if ~isBetter
      break
    end
    isDone = cost - newCost <= 1e-14 * cost;
    free = candidate;
    cost = newCost;
    num = newNum;
    step = newStep;
    if isDone
      break
    end
  end
  den = conv(fixed, free);
end
%=============================================================================
function [cost, num, step] = evaluate(free, response, powers, fixedValues)
  % best numerator for these poles, distance to the response, and next change of the poles
  count = numel(free);
  freeValues = powers(:, 1:count) * free.';
  basis = powers ./ (fixedValues .* freeValues);
  M = [real(basis); imag(basis)];
  target = [real(response); imag(response)];
  num = pinv(M) * target;
  difference = target - M * num;
  cost = norm(difference);
  slope = -(basis * num) .* powers(:, 2:count) ./ freeValues;
  slope = [real(slope); imag(slope)];
  slope = slope - M * (pinv(M) * slope);
  step = pinv(slope) * difference;
  num = num.';
end
%=============================================================================
