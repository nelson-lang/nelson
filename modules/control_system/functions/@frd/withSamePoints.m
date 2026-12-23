%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function model = withSamePoints(sys, model)
  % converts a gain or a model to the frequencies of sys
  if isa(model, 'frd')
    left = sys.FrequencyValue;
    right = chgFreqUnit(model, sys.FrequencyUnitValue).FrequencyValue;
    if numel(left) ~= numel(right) || any(abs(left - right) > 1e-8 * max(abs(left), abs(right)))
      error('Nelson:control_system:frequencyMismatch', 'The models must have the same frequencies.');
    end
    model.FrequencyValue = left;
    model.FrequencyUnitValue = sys.FrequencyUnitValue;
  elseif isa(model, 'lti')
    model = frd(model, sys.FrequencyValue, sys.FrequencyUnitValue);
  elseif isnumeric(model) && ismatrix(model)
    gain = double(full(model));
    model = frd();
    model.ResponseValue = repmat(gain, [1, 1, numel(sys.FrequencyValue)]);
    model.FrequencyValue = sys.FrequencyValue;
    model.FrequencyUnitValue = sys.FrequencyUnitValue;
    model.TimeUnitValue = sys.TimeUnitValue;
    model.TsValue = sys.TsValue;
  else
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
end
%=============================================================================
