%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function values = mapOutputs(outputCount, fcn, args)
  % outputs of a function applied to each model, one cell for each output
  count = max(outputCount, 1);
  [results, sz, grid] = applyToModels(fcn, count, args);
  values = cell(1, count);
  for k = 1:count
    values{k} = joinResults(results(k, :), sz);
    if isa(values{k}, 'lti') && ~isempty(values{k}.ModelsValue)
      values{k}.SamplingGridValue = grid;
    end
  end
end
%=============================================================================
function [results, sz, grid] = applyToModels(fcn, count, args)
  lists = cellfun(@(x) lti.modelList(x), args, 'UniformOutput', false);
  sz = [1, 1];
  grid = [];
  for k = 1:numel(lists)
    sz = commonSize(sz, size(lists{k}));
    if isempty(grid) && lti.isModelArray(args{k})
      grid = args{k}.SamplingGridValue;
    end
  end
  for k = 1:numel(lists)
    current = size(lists{k});
    current(end + 1:numel(sz)) = 1;
    if ~isscalar(lists{k}) && ~isequal(current, sz)
      copies = sz ./ current;
      lists{k} = repmat(lists{k}, copies);
      grid = [];
    end
  end
  total = prod(sz);
  results = cell(count, total);
  for k = 1:total
    values = cell(1, numel(lists));
    for j = 1:numel(lists)
      values{j} = lists{j}{min(k, numel(lists{j}))};
    end
    out = cell(1, count);
    [out{1:count}] = fcn(values{:});
    results(:, k) = out(:);
  end
end
%=============================================================================
function sz = commonSize(left, right)
  n = max(numel(left), numel(right));
  left(end + 1:n) = 1;
  right(end + 1:n) = 1;
  if any(left ~= right & left ~= 1 & right ~= 1)
    error('Nelson:control_system:modelArrayDimensions', 'The dimensions of the model arrays must agree.');
  end
  sz = max(left, right);
end
%=============================================================================
function res = joinResults(results, sz)
  if any(cellfun(@(x) isa(x, 'lti'), results))
    res = lti.arrayOfModels(reshape(results, sz));
  else
    res = lti.joinPages(results, sz);
  end
end
%=============================================================================
