%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = arrayProperty(sys, name)
  % value of a property for all the models
  models = sys.ModelsValue;
  isDelay = any(strcmp(name, {'InputDelay', 'OutputDelay', 'IODelay', 'InternalDelay'}));
  isData = any(strcmp(name, {'A', 'B', 'C', 'D', 'E', 'Numerator', 'Denominator', 'Z', 'P', 'K', 'ResponseData'}));
  if ~isDelay && ~isData
    value = sys.(name);
    return
  end
  if isa(sys, 'ss') && isData
    counts = cellfun(@(x) size(x.A, 1), models);
    if any(counts(:) ~= counts(1))
      error('Nelson:control_system:varyingStates', ...
        'The number of states is not the same for all the models. Select one model of the array.');
    end
  end
  pages = cellfun(@(x) x.(name), models, 'UniformOutput', false);
  if isDelay && all(cellfun(@(x) isequal(x, pages{1}), pages(:)))
    value = pages{1};
    return
  end
  value = lti.joinPages(reshape(pages, 1, []), size(models));
end
%=============================================================================
