%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [res, stateMap] = absorbDelay(sys)
  % replaces the delays of a discrete-time model by poles at z = 0
  % the state of the result is stateMap * x
  if lti.isModelArray(sys)
    values = lti.mapOutputs(nargout, @absorbDelay, {sys});
    res = values{1};
    stateMap = values{end};
    return
  end
  if sys.Ts == 0
    error('Nelson:control_system:invalidType', '%s expected.', 'Discrete model');
  end
  if ~isa(sys, 'ss')
    res = lti.delaysAsPoles(sys);
    if isa(res, 'tf') && any(strcmp(res.VariableValue, {'z^-1', 'q^-1'}))
      res = trimDelayOperator(res);
    end
    stateMap = [];
    return
  end
  n = size(sys.A, 1);
  outputDelay = sys.OutputDelay;
  inputDelay = sys.InputDelay;
  model = delaysAsStates(sys);
  model.InputDelayValue = 0;
  model.OutputDelayValue = 0;
  model = delayChain(outputDelay, sys.Ts) * model * delayChain(inputDelay, sys.Ts);
  added = sum(outputDelay);
  total = size(model.A, 1);
  stateMap = zeros(total, n);
  stateMap(added + (1:n), :) = eye(n);
  [A, B, C, D, E] = fullMatrices(model);
  res = sys;
  res.InputDelayValue = 0;
  res.OutputDelayValue = 0;
  res = withMatrices(res, A, B, C, D, E, []);
  if total ~= n
    res.StateNameValue = {};
    res.StatePathValue = {};
    res.StateUnitValue = {};
  end
end
%=============================================================================
function sys = trimDelayOperator(sys)
  % no common power of z^-1 at the end of the polynomials
  for k = 1:numel(sys.NumeratorValue)
    num = sys.NumeratorValue{k};
    den = sys.DenominatorValue{k};
    last = max([find(num ~= 0, 1, 'last'), find(den ~= 0, 1, 'last')]);
    sys.NumeratorValue{k} = num(1:last);
    sys.DenominatorValue{k} = den(1:last);
  end
end
%=============================================================================
function model = delayChain(delays, Ts)
  % shift registers, the first state being the oldest value
  if any(delays > 0)
    [A, B, C, D] = shiftRegisters(delays);
    model = ss(A, B, C, D, Ts);
  else
    model = eye(numel(delays));
  end
end
%=============================================================================
function [A, B, C, D] = shiftRegisters(delays)
  total = sum(delays);
  count = numel(delays);
  A = zeros(total);
  B = zeros(total, count);
  C = zeros(count, total);
  D = diag(double(delays == 0));
  first = 1;
  for k = find(delays > 0).'
    last = first + delays(k) - 1;
    C(k, first) = 1;
    B(last, k) = 1;
    for position = first:last - 1
      A(position, position + 1) = 1;
    end
    first = last + 1;
  end
end
%=============================================================================
