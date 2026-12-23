%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = arrayOfModels(models)
  % array with the models of a cell array, which all have the same class, size and sample time
  if isscalar(models)
    sys = models{1};
    return
  end
  if isempty(models)
    error('Nelson:control_system:emptyModelArray', 'All the models of an array cannot be deleted.');
  end
  for name = {'frd', 'ss', 'zpk', 'tf'}
    className = name{1};
    if any(cellfun(@(x) isa(x, className), models(:)))
      break
    end
  end
  reference = models(cellfun(@(x) isa(x, 'frd'), models(:)));
  Ts = [];
  for k = 1:numel(models)
    if ~isempty(reference)
      models{k} = withSamePoints(reference{1}, models{k});
    elseif ~isa(models{k}, className)
      models{k} = feval(className, models{k});
    end
    if isempty(Ts) && ~isstatic(models{k})
      Ts = models{k}.TsValue;
    end
  end
  sz = size(models{1});
  for k = 1:numel(models)
    if ~isequal(size(models{k}), sz)
      error('Nelson:control_system:modelArraySize', 'All the models of an array must have the same number of inputs and outputs.');
    end
    if ~isempty(Ts) && models{k}.TsValue ~= Ts
      if ~isstatic(models{k})
        error('Nelson:control_system:modelArrayTs', 'All the models of an array must have the same sample time.');
      end
      models{k}.TsValue = Ts;
      if ~isa(models{k}, 'ss')
        models{k}.VariableValue = lti.variableForSampleTime('', Ts);
      end
    end
  end
  sys = models{1};
  sys.ModelsValue = models;
end
%=============================================================================
