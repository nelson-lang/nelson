%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = delaysAsPoles(sys)
  % discrete-time tf or zpk model whose delays are replaced by poles at zero
  total = lti.channelDelays(sys);
  terms = channelTerms(sys);
  for k = 1:numel(terms)
    if isa(sys, 'zpk')
      terms{k}{2} = [terms{k}{2}; zeros(total(k), 1)];
    else
      terms{k}{2} = [terms{k}{2}, zeros(1, total(k))];
    end
  end
  if isa(sys, 'zpk')
    result = zpk.fromTerms(terms, sys.TsValue);
  else
    result = tf.fromTerms(terms, sys.TsValue);
  end
  result.VariableValue = sys.VariableValue;
  sys.InputDelayValue = 0;
  sys.OutputDelayValue = 0;
  sys.IODelayValue = 0;
  if isa(sys, 'zpk')
    sys.ZValue = result.ZValue;
    sys.PValue = result.PValue;
    sys.KValue = result.KValue;
  else
    sys.NumeratorValue = result.NumeratorValue;
    sys.DenominatorValue = result.DenominatorValue;
  end
end
%=============================================================================
