%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [res, sys] = isproper(sys, option)
  % true when no numerator has a higher degree than its denominator
  % the second output is a model without algebraic states
  narginchk(1, 2);
  nargoutchk(0, 2);
  if nargin == 2 && ~strncmp(option, 'elem', 4)
    error('Nelson:control_system:invalidOption', '%s expected.', "'elem'");
  end
  if lti.isModelArray(sys)
    res = lti.collectModels(sys, @isproper);
    if nargin < 2
      res = all(res(:));
    end
    return
  end
  if ~isa(sys, 'ss')
    terms = channelTerms(sys);
    res = all(cellfun(@isProperTerm, terms(:)));
    return
  end
  [A, B, C, D, E, delays] = fullMatrices(sys);
  res = true;
  if isempty(E) || rcond(E) > eps
    return
  end
  [U, S, V] = svd(E);
  s = diag(S);
  n = sum(s > numel(s) * eps * max(s));
  A = U' * A * V;
  a = n + 1:size(A, 1);
  if rcond(A(a, a)) < eps
    if ~isempty(delays)
      res = false;
      return
    end
    model = tf(sys);
    res = isproper(model);
    if res
      model = ss(model);
      sys = withMatrices(sys, model.A, model.B, model.C, model.D, model.E, []);
    end
    return
  end
  B = U' * B;
  C = C * V;
  x = 1:n;
  gain = A(x, a) / A(a, a);
  D = D - C(:, a) * (A(a, a) \ B(a, :));
  Cx = C(:, x) - C(:, a) * (A(a, a) \ A(a, x));
  Bx = B(x, :) - gain * B(a, :);
  Ax = A(x, x) - gain * A(a, x);
  E = S(x, x);
  if n == 0
    Ax = [];
    E = [];
  end
  sys = withMatrices(sys, Ax, Bx, Cx, D, E, delays);
  sys.StateNameValue = {};
  sys.StatePathValue = {};
  sys.StateUnitValue = {};
end
%=============================================================================
function res = isProperTerm(term)
  if numel(term) == 3
    res = numel(term{1}) <= numel(term{2}) || term{3} == 0;
  else
    res = degree(term{1}) <= degree(term{2});
  end
end
%=============================================================================
function n = degree(p)
  n = numel(p) - find(p ~= 0, 1);
  if isempty(n)
    n = -1;
  end
end
%=============================================================================
