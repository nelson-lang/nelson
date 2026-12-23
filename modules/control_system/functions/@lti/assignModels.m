%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = assignModels(sys, subs, value)
  % sys(i, j, k, ...) = value, or deletion of models or channels when the value is []
  models = lti.modelList(sys);
  selection = subs(3:end);
  if isempty(selection)
    selection = {':'};
  end
  isWhole = isequal(subs{1}, ':') && isequal(subs{2}, ':');
  if isnumeric(value) && isempty(value)
    if all(cellfun(@(x) isequal(x, ':'), selection))
      parts = subs(1:2);
      models = cellfun(@(x) subsasgn(x, substruct('()', parts), []), models, 'UniformOutput', false);
    elseif isWhole
      models(selection{:}) = [];
    else
      error('Nelson:types:invalidIndex:statementACanOnlyContainOne', ...
        'Statement A(...) = [] can only contain one non-colon index.');
    end
    sys = lti.arrayOfModels(models);
    return
  end
  if isscalar(selection) && iscolumn(models) && ~isequal(selection{1}, ':')
    % the array grows as a column
    selection{2} = 1;
  end
  values = lti.modelList(value);
  first = models{1};
  [ny, nu] = size(first);
  previous = numel(models);
  index = reshape(1:previous, size(models));
  index(selection{:}) = 0;
  selected = find(index(:) == 0);
  if numel(models) ~= numel(index)
    % the models added between the old and the new ones are null
    grown = cell(size(index));
    old = reshape(1:previous, size(models));
    positions = cell(1, ndims(old));
    for k = 1:previous
      [positions{:}] = ind2sub(size(old), k);
      grown{positions{:}} = models{k};
    end
    isMissing = cellfun('isempty', grown);
    if isWhole
      [ny, nu] = size(values{1});
    end
    null = feval(class(first), zeros(ny, nu));
    grown(isMissing) = {null};
    models = grown;
    selected = find(isSelected(size(index), selection));
  end
  if ~isscalar(values) && numel(values) ~= numel(selected)
    error('Nelson:control_system:modelArrayDimensions', 'The dimensions of the model arrays must agree.');
  end
  for k = 1:numel(selected)
    item = values{min(k, numel(values))};
    if isWhole && islti(item)
      models{selected(k)} = item;
    else
      models{selected(k)} = subsasgn(models{selected(k)}, substruct('()', subs(1:2)), item);
    end
  end
  sizes = cellfun(@(x) numel(x), models);
  if any(sizes(:) ~= sizes(1))
    [ny, nu] = size(models{selected(1)});
    for k = reshape(find(sizes < max(sizes(:))), 1, [])
      models{k} = subsasgn(models{k}, substruct('()', {ny, nu}), 0);
    end
  end
  sys = lti.arrayOfModels(models);
end
%=============================================================================
function res = isSelected(sz, selection)
  res = false(sz);
  res(selection{:}) = true;
end
%=============================================================================
