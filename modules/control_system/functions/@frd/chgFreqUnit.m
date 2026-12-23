%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = chgFreqUnit(sys, unit)
  % same frequencies in another unit
  if lti.isModelArray(sys)
    sys = lti.mapModels(@chgFreqUnit, sys, unit);
    return
  end
  narginchk(2, 2);
  nargoutchk(0, 1);
  unit = frd.unitName(unit);
  factor = frd.unitFactor(sys.FrequencyUnitValue, sys.TimeUnitValue) / frd.unitFactor(unit, sys.TimeUnitValue);
  sys.FrequencyValue = sys.FrequencyValue * factor;
  sys.FrequencyUnitValue = unit;
end
%=============================================================================
