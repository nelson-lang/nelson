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
  if isscalar(sys.KValue)
    if sys.KValue == 0
      res = zpk(zeros(0, 1), zeros(0, 1), NaN, sys.TsValue);
    else
      res = zpk(sys.PValue, sys.ZValue, 1 / sys.KValue, sys.TsValue);
    end
  else
    model = inverseData(tf(sys));
    if any(isnan(model.Numerator{1}))
      res = zpk(NaN(size(sys)));
      res.TsValue = sys.TsValue;
    else
      res = zpk(model);
    end
  end
  res.VariableValue = sys.VariableValue;
  res.TimeUnitValue = sys.TimeUnitValue;
end
%=============================================================================
