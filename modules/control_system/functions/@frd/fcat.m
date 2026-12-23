%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = fcat(varargin)
  % puts together the frequencies of several models
  if lti.isModelArray(varargin{:})
    sys = lti.mapModels(@fcat, varargin{:});
    return
  end
  nargoutchk(0, 1);
  sys = varargin{1};
  for k = 2:nargin
    other = varargin{k};
    if ~isa(sys, 'frd') || ~isa(other, 'frd')
      error('Nelson:control_system:invalidType', '%s expected.', 'Frequency response data');
    end
    if ~isequal(size(sys), size(other)) || sys.TsValue ~= other.TsValue
      error('Nelson:control_system:fcatModels', 'The models must have the same channels and the same sample time.');
    end
    if ~isequal(lti.channelDelays(sys), lti.channelDelays(other))
      sys = absorbResponseDelays(sys);
      other = absorbResponseDelays(other);
    end
    other = chgFreqUnit(other, sys.FrequencyUnitValue);
    [frequency, order] = sort([sys.FrequencyValue; other.FrequencyValue]);
    if any(diff(frequency) <= 1e-12 * abs(frequency(2:end)))
      error('Nelson:control_system:repeatedFrequency', 'Each frequency can only be given once.');
    end
    response = cat(3, sys.ResponseValue, other.ResponseValue);
    sys.FrequencyValue = frequency;
    sys.ResponseValue = response(:, :, order);
  end
end
%=============================================================================
