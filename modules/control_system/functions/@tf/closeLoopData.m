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
    x = channelTerms(left);
    y = channelTerms(right);
    denominator = conv(x{1}{2}, y{1}{2}) - sgn * conv(x{1}{1}, y{1}{1});
    sys = tf.fromTerms({{conv(x{1}{1}, y{1}{2}), denominator}}, Ts);
  else
    loop = joinData(right, left, 'product', Ts);
    if sgn == 1
      loop = negateData(loop);
    end
    loop = joinData(tf(eye(size(left, 2))), loop, 'sum', Ts);
    sys = joinData(left, inverseData(loop), 'product', Ts);
  end
  sys.VariableValue = lti.variableForSampleTime(mergeTfVariable(left, right), Ts);
end
%=============================================================================
