%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = nyquist(sys, w)
  % real and imaginary parts of the response
  % nyquist(sys)
  % [re, im, w] = nyquist(sys)
  if lti.isModelArray(sys)
    lti.plotModels(@nyquist, nargout, {sys});
    return
  end
  narginchk(1, 2);
  nargoutchk(0, 3);
  if nargin < 2
    w = sys.FrequencyValue * frd.unitFactor(sys.FrequencyUnitValue, sys.TimeUnitValue);
  end
  H = freqresp(sys, w);
  if nargout == 0
    if ~issiso(sys)
      error('Nelson:control_system:invalidType', '%s expected.', 'SISO LTI model');
    end
    ax = gca();
    plot(ax, real(H(:)), imag(H(:)), 'b-', real(H(:)), -imag(H(:)), 'b-', -1, 0, 'r+');
    title(ax, _('Nyquist Diagram'));
    xlabel(ax, _('Real Axis'));
    ylabel(ax, _('Imaginary Axis'));
    return
  end
  varargout = {real(H), imag(H), w};
end
%=============================================================================
