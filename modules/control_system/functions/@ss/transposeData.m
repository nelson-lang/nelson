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
  [A, B, C, D, E, delays] = fullMatrices(sys);
  res = ss();
  res.TsValue = sys.TsValue;
  res = withMatrices(res, A.', C.', B.', D.', E.', delays);
  res.StateNameValue = sys.StateNameValue;
  res.StatePathValue = sys.StatePathValue;
  res.StateUnitValue = sys.StateUnitValue;
  res.TimeUnitValue = sys.TimeUnitValue;
end
%=============================================================================
