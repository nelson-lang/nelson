%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = selectModels(sys, subs)
  % models selected by the third and next indices
  models = lti.modelList(sys);
  sz = size(models);
  for k = 1:numel(subs)
    if ischar(subs{k}) && strcmp(subs{k}, ':')
      continue
    end
    if k == numel(subs)
      limit = prod(sz(min(k, numel(sz) + 1):end));
    else
      limit = size(models, k);
    end
    index = subs{k};
    if islogical(index)
      index = find(index);
      subs{k} = index;
    end
    if ~isnumeric(index) || any(index(:) < 1) || any(index(:) > limit) || any(index(:) ~= fix(index(:)))
      error('Nelson:control_system:indexOutOfRange', 'some index in %s is out of range.', 'sys');
    end
  end
  grid = sys.SamplingGridValue;
  sys = lti.arrayOfModels(models(subs{:}));
  sys.SamplingGridValue = [];
  if ~isempty(grid) && isstruct(grid)
    sys.SamplingGridValue = structfun(@(x) x(subs{:}), grid, 'UniformOutput', false);
  end
end
%=============================================================================
