%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = mpower(base, n)
  if lti.isModelArray(base)
    sys = lti.mapModels(@mpower, base, n);
    return
  end
  if ~islti(base)
    error('Nelson:control_system:invalidType', '%s expected.', 'Integer exponent');
  end
  mustBeNumeric(n, 2);
  mustBeInteger(n, 2);
  mustBeScalarOrEmpty(n, 2);
  mustBeNonempty(n, 2);
  [outputCount, inputCount] = size(base);
  if outputCount ~= inputCount
    error('Nelson:control_system:squareModel', 'The model must have as many inputs as outputs.');
  end
  if n == 0
    [~, sys] = lti.toCommonModel(base, eye(outputCount));
    sys.TsValue = base.TsValue;
    sys.TimeUnitValue = base.TimeUnitValue;
    if ~isa(sys, 'ss')
      sys.VariableValue = base.VariableValue;
    end
    sys.InputNameValue = base.InputNameValue;
    sys.OutputNameValue = base.OutputNameValue;
    return
  end
  sys = lti.clearDescription(base);
  for k = 2:abs(n)
    sys = sys * base;
  end
  if n < 0
    sys = inv(sys);
  end
end
%=============================================================================
