%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [H, phase] = ltiDelayedResponse(sys, w)
  % frequency response of a model with one input and one output, and its phase in degrees
  w = reshape(w, 1, []);
  total = lti.channelDelays(sys) * w;
  if sys.Ts ~= 0
    total = total * abs(sys.Ts);
  end
  sys.InputDelay = 0;
  sys.OutputDelay = 0;
  if ~isa(sys, 'ss')
    sys.IODelay = 0;
  end
  H = reshape(freqresp(sys, w), 1, []);
  phase = angle(H);
  phase(2:end) = phase(2:end) - cumsum(2 * pi * round(diff(phase) / (2 * pi)));
  phase = (phase - total) * 180 / pi;
  H = H .* exp(-1i * total);
end
%=============================================================================
