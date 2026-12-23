%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = joinPages(pages, sz)
  % values of the models after the dimensions of a value, shorter columns being filled with NaN
  rows = cellfun('size', pages, 1);
  columns = cellfun('size', pages, 2);
  if any(columns ~= columns(1))
    error('Nelson:control_system:modelArrayValues', ...
      'The values of the models have different sizes. Select one model of the array.');
  end
  if any(rows ~= rows(1))
    if columns(1) ~= 1 || ~isnumeric(pages{1})
      error('Nelson:control_system:modelArrayValues', ...
        'The values of the models have different sizes. Select one model of the array.');
    end
    for k = 1:numel(pages)
      pages{k} = [pages{k}; NaN(max(rows) - rows(k), 1)];
    end
  end
  pageSize = size(pages{1});
  pages = cellfun(@(x) x(:), pages, 'UniformOutput', false);
  res = reshape([pages{:}], [pageSize, sz]);
end
%=============================================================================
