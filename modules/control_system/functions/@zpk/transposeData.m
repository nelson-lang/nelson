%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = transposeData(sys)
  res = zpk.fromTerms(channelTerms(sys).', sys.TsValue);
  res.VariableValue = sys.VariableValue;
  res.TimeUnitValue = sys.TimeUnitValue;
end
%=============================================================================
