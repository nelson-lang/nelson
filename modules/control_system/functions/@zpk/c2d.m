%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [sysOut, stateMap] = c2d(sys, varargin)
  if lti.isModelArray(sys)
    sysOut = lti.mapModels(@c2d, sys, varargin{:});
    stateMap = [];
    return
  end
  stateMap = [];
  method = 'Z';
  if nargin > 2
    [method, ~, options] = lti.conversionMethod([{sys}, varargin], true);
  end
  if method == 'M' && options.ThiranOrder == 0
    if ~issiso(sys)
      error('Nelson:control_system:invalidType', '%s expected.', 'SISO LTI model');
    end
    Ts = varargin{1};
    [z, p, k] = lti.matchedTerm(sys.ZValue{1}, sys.PValue{1}, sys.KValue, Ts, true);
    sysOut = matchedModel(sys, z, p, k, Ts);
    inputDelay = floor(sys.InputDelay / Ts + 1e-10);
    sysOut.InputDelay = inputDelay;
    sysOut.IODelay = round(lti.channelDelays(sys) / Ts) - inputDelay;
    return
  end
  sysOut = zpk(c2d(tf(sys), varargin{:}));
end
%=============================================================================
function sysOut = matchedModel(sys, z, p, k, Ts)
  sysOut = lti.copyModelMetadata(zpk(z, p, k, Ts), sys);
  sysOut.TsValue = Ts;
  sysOut.VariableValue = 'z';
  sysOut.InputDelayValue = 0;
  sysOut.OutputDelayValue = 0;
  sysOut.IODelayValue = 0;
end
%=============================================================================
