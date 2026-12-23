%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = inverseData(sys)
  terms = channelTerms(sys);
  if isscalar(terms)
    if all(terms{1}{1} == 0)
      terms = {{NaN, 1}};
    else
      terms = {{terms{1}{2}, terms{1}{1}}};
    end
  else
    terms = lti.invertTerms(terms);
  end
  res = tf.fromTerms(terms, sys.TsValue);
  res.VariableValue = sys.VariableValue;
  res.TimeUnitValue = sys.TimeUnitValue;
end
%=============================================================================
