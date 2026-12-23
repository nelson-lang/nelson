%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = validateVariable(sys, value)
  value = lti.validateTextScalar('Variable', value);
  supported = {'s', 'p', 'z', 'q', 'z^-1', 'q^-1'};
  if ~any(strcmp(value, supported))
    error('Nelson:control_system:invalidVariable', '%s expected.', "'s', 'p', 'z', 'q', 'z^-1', or 'q^-1'");
  end
  isContinuous = any(strcmp(value, {'s', 'p'}));
  if sys.TsValue == 0 && ~isContinuous && ~isstatic(sys)
    error('Nelson:control_system:invalidVariable:discreteTimeVariableRequiresADiscrete', ...
      'Discrete-time variable requires a discrete-time model.');
  end
  if sys.TsValue ~= 0 && isContinuous
    error('Nelson:control_system:invalidVariable:continuousTimeVariableRequiresAContinuous', ...
      'Continuous-time variable requires a continuous-time model.');
  end
end
%=============================================================================
