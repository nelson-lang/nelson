%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = setArrayProperty(sys, name, value)
  % the third and next dimensions of a value are those of the model array
  models = sys.ModelsValue;
  grid = sys.SamplingGridValue;
  if strcmp(name, 'SamplingGrid')
    if ~isempty(value)
      if ~isstruct(value) || ~isscalar(value) || ~all(structfun(@(x) isequal(size(x), size(models)), value))
        error('Nelson:control_system:samplingGridSize', ...
          'A structure is expected, with one value for each model in every field.');
      end
    else
      value = [];
    end
    sys.SamplingGridValue = value;
    return
  end
  if (isnumeric(value) || iscell(value)) && ndims(value) > 2
    count = size(value);
    if prod(count(3:end)) ~= numel(models)
      error('Nelson:control_system:modelArrayDimensions', 'The dimensions of the model arrays must agree.');
    end
  end
  for k = 1:numel(models)
    models{k} = assignProperty(models{k}, name, lti.pageOf(value, k));
  end
  sys = lti.arrayOfModels(models);
  sys.SamplingGridValue = grid;
end
%=============================================================================
