%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = closeLoopData(left, right, sgn, Ts)
  if issiso(left)
    rules = tf.termRules();
    numerator = poly(reshape([left.ZValue{1}; right.ZValue{1}], 1, []));
    denominator = poly(reshape([left.PValue{1}; right.PValue{1}], 1, []));
    loopGain = -sgn * left.KValue * right.KValue;
    closed = rules.add({denominator, 1}, {loopGain * numerator, 1});
    closed = closed{1};
    if all(closed == 0)
      error('Nelson:control_system:singularModel', 'The model is not invertible.');
    end
    closed = closed(find(closed ~= 0, 1):end);
    sys = zpk([left.ZValue{1}; right.PValue{1}], roots(closed), left.KValue / closed(1), Ts);
  else
    sys = zpk(closeLoopData(tf(left), tf(right), sgn, Ts));
  end
  sys.VariableValue = lti.variableForSampleTime(mergeTfVariable(left, right), Ts);
end
%=============================================================================
