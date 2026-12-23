%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function obj = applyPropertyPairs(obj, args)
  if mod(length(args), 2) ~= 0
    error('Nelson:control_system:nameValuePair', '%s expected.', 'Name-value arguments');
  end
  names = cell(1, length(args) / 2);
  for k = 1:numel(names)
    names{k} = lti.resolvePropertyName(args{2 * k - 1}, lti.propertyNames(class(obj), true));
  end
  order = 1:numel(names);
  if any(strcmp(names, 'Ts')) && any(strcmp(names, 'Variable'))
    % the variable is checked with the new sample time
    order = [find(strcmp(names, 'Ts')), find(~strcmp(names, 'Ts'))];
    obj.VariableValue = lti.variableForSampleTime('', obj.TsValue);
  end
  for k = order
    if lti.isModelArray(obj)
      obj = lti.setArrayProperty(obj, names{k}, args{2 * k});
    else
      obj = assignProperty(obj, names{k}, args{2 * k});
    end
  end
end
%=============================================================================
