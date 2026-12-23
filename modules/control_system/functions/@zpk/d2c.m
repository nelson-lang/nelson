%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sysOut = d2c(sys, varargin)
  if lti.isModelArray(sys)
    sysOut = lti.mapModels(@d2c, sys, varargin{:});
    return
  end
  if nargin > 1 && lti.conversionMethod([{sys}, varargin], false) == 'M'
    if ~issiso(sys)
      error('Nelson:control_system:invalidType', '%s expected.', 'SISO LTI model');
    end
    if ~isdt(sys)
      error('Nelson:control_system:invalidType', '%s expected.', 'Discrete model');
    end
    Ts = abs(sys.Ts);
    [z, p, k] = lti.matchedTerm(sys.ZValue{1}, sys.PValue{1}, sys.KValue, Ts, false);
    sysOut = lti.copyModelMetadata(zpk(z, p, k), sys);
    sysOut.TsValue = 0;
    sysOut.VariableValue = 's';
    sysOut.InputDelayValue = sys.InputDelayValue * Ts;
    sysOut.OutputDelayValue = sys.OutputDelayValue * Ts;
    sysOut.IODelayValue = sys.IODelayValue * Ts;
    return
  end
  sysOut = zpk(d2c(tf(sys), varargin{:}));
end
%=============================================================================
