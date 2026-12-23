%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = pade(sys, inputOrder, outputOrder, channelOrder)
  % replaces the delays by rational models
  % sysx = pade(sys, N)
  % sysx = pade(sys, NU, NY, NINT)
  if lti.isModelArray(sys)
    orders = {inputOrder};
    if nargin > 2
      orders{2} = outputOrder;
    end
    if nargin > 3
      orders{3} = channelOrder;
    end
    res = lti.mapModels(@pade, sys, orders{:});
    return
  end
  narginchk(2, 4);
  nargoutchk(0, 1);
  [ny, nu] = size(sys);
  if nargin < 3
    outputOrder = inputOrder;
    if nargin < 4 && ~isscalar(outputOrder)
      outputOrder = max(outputOrder(:));
    end
  end
  if nargin < 4
    channelOrder = outputOrder;
    if ~isscalar(channelOrder)
      channelOrder = max(channelOrder(:));
    end
  end
  inputOrder = expandOrder(inputOrder, [nu, 1]);
  outputOrder = expandOrder(outputOrder, [ny, 1]);
  if sys.Ts ~= 0
    res = absorbDelay(sys);
    return
  end
  inputDelay = sys.InputDelay;
  outputDelay = sys.OutputDelay;
  sys.InputDelayValue = 0;
  sys.OutputDelayValue = 0;
  res = sys;
  if isa(sys, 'ss')
    res = replaceInternalDelays(sys, expandOrder(channelOrder, [numel(sys.InternalDelay), 1]));
    res = seriesModel(outputDelay, outputOrder) * res * seriesModel(inputDelay, inputOrder);
  else
    channelOrder = expandOrder(channelOrder, [ny, nu]);
    channelDelay = sys.IODelay;
    sys.IODelayValue = 0;
    res.IODelayValue = 0;
    terms = channelTerms(res);
    for i = 1:ny
      for j = 1:nu
        terms{i, j} = multiplyTerm(sys, terms{i, j}, inputDelay(j), inputOrder(j));
        terms{i, j} = multiplyTerm(sys, terms{i, j}, channelDelay(i, j), channelOrder(i, j));
        terms{i, j} = multiplyTerm(sys, terms{i, j}, outputDelay(i), outputOrder(i));
      end
    end
    if isa(sys, 'zpk')
      res = zpk.fromTerms(terms, 0);
    else
      res = tf.fromTerms(terms, 0);
    end
    res.VariableValue = sys.VariableValue;
    res = lti.copyModelMetadata(res, sys);
    channelDelay(~isinf(channelOrder)) = 0;
    res.IODelay = channelDelay;
  end
  res.InputDelay = keptDelay(inputDelay, inputOrder);
  res.OutputDelay = keptDelay(outputDelay, outputOrder);
end
%=============================================================================
function delay = keptDelay(delay, order)
  delay(~isinf(order)) = 0;
end
%=============================================================================
function order = expandOrder(order, sz)
  if isscalar(order)
    order = repmat(order, sz);
  elseif numel(order) ~= prod(sz)
    error('Nelson:control_system:padeOrder', 'One approximation order per delay expected.');
  end
  order = reshape(order, sz);
  if any(order(:) < 0) || any(order(:) ~= round(order(:)))
    error('Nelson:control_system:padeOrder', 'One approximation order per delay expected.');
  end
end
%=============================================================================
function term = multiplyTerm(sys, term, delay, order)
  if delay == 0 || isinf(order) || order == 0
    return
  end
  [numerator, denominator] = pade(delay, order);
  if isa(sys, 'zpk')
    term = {[term{1}; roots(numerator)], [term{2}; roots(denominator)], term{3} * numerator(1)};
  else
    term = {conv(term{1}, numerator), conv(term{2}, denominator)};
  end
end
%=============================================================================
function model = seriesModel(delays, orders)
  % one rational model per channel
  if ~any(delays > 0 & orders > 0 & ~isinf(orders))
    model = eye(numel(delays));
    return
  end
  A = [];
  B = [];
  C = [];
  D = [];
  for k = 1:numel(delays)
    order = orders(k);
    if isinf(order) || delays(k) == 0
      order = 0;
    end
    [Ak, Bk, Ck, Dk] = pade(delays(k), order);
    A = blkdiag(A, Ak);
    B = blkdiag(B, Bk);
    C = blkdiag(C, Ck);
    D = blkdiag(D, Dk);
  end
  model = ss(A, B, C, D);
end
%=============================================================================
function sys = replaceInternalDelays(sys, orders)
  delays = sys.InternalDelay;
  replaced = find(~isinf(orders)).';
  if isempty(replaced)
    return
  end
  kept = find(isinf(orders)).';
  [ny, nu] = size(sys);
  [H, ~] = getDelayModel(sys);
  outputs = [1:ny, ny + kept, ny + replaced];
  inputs = [1:nu, nu + kept, nu + replaced];
  H = selectChannels(H, outputs, inputs);
  rational = seriesModel(delays(replaced), orders(replaced));
  if isnumeric(rational)
    rational = ss(rational);
  end
  count = numel(replaced);
  outer1 = ny + numel(kept);
  outer2 = nu + numel(kept);
  total1 = outer1 + count;
  total2 = outer2 + count;
  inputMap = [eye(outer2); zeros(2 * count, outer2)];
  outputMap = [eye(outer1), zeros(outer1, 2 * count)];
  feedbackMap = zeros(total2 + count, total1 + count);
  feedbackMap(outer2 + (1:count), total1 + (1:count)) = eye(count);
  feedbackMap(total2 + (1:count), outer1 + (1:count)) = eye(count);
  H = joinWithMaps(H, rational, inputMap, feedbackMap, outputMap, 0);
  if ~isempty(kept)
    H = connectDelays(H, delays(kept));
  end
  [A, B, C, D, E, delays] = fullMatrices(H);
  sys = withMatrices(sys, A, B, C, D, E, delays);
  sys.StateNameValue = {};
  sys.StatePathValue = {};
  sys.StateUnitValue = {};
end
%=============================================================================
