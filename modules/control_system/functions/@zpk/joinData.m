%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = joinData(left, right, operation, Ts)
  terms = lti.joinTerms(channelTerms(left), channelTerms(right), operation, zpk.termRules());
  sys = zpk.fromTerms(terms, Ts);
  sys.VariableValue = lti.variableForSampleTime(mergeTfVariable(left, right), Ts);
end
%=============================================================================
