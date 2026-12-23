%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = bode(sys, varargin)
  % magnitude and phase of the response
  % bode(sys)
  % [magnitude, phase, w] = bode(sys)
  % [magnitude, phase, w] = bode(sys, w)
  if lti.isModelArray(sys)
    lti.plotModels(@bode, nargout, [{sys}, varargin]);
    return
  end
  narginchk(1, 3);
  nargoutchk(0, 3);
  w = sys.FrequencyValue * frd.unitFactor(sys.FrequencyUnitValue, sys.TimeUnitValue);
  lineSpec = '-';
  for k = 1:numel(varargin)
    if ischar(varargin{k})
      lineSpec = varargin{k};
    else
      w = sort(varargin{k}(:));
    end
  end
  H = freqresp(sys, w);
  phase = unwrap(angle(H), [], 3) * 180 / pi;
  if nargout == 0
    if ~issiso(sys)
      error('Nelson:control_system:invalidType', '%s expected.', 'SISO LTI model');
    end
    magnitudeAxes = subplot(2, 1, 1);
    semilogx(magnitudeAxes, w, 20 * log10(abs(H(:))), lineSpec);
    title(magnitudeAxes, _('Bode Diagram'));
    ylabel(magnitudeAxes, _('Magnitude [dB]'));
    phaseAxes = subplot(2, 1, 2);
    semilogx(phaseAxes, w, phase(:), lineSpec);
    ylabel(phaseAxes, _('Phase [deg]'));
    xlabel(phaseAxes, _('Frequency [rad/s]'));
    return
  end
  varargout = {abs(H), phase, w};
end
%=============================================================================
