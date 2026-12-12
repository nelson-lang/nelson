%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function labels = graphPlotLabels(labels, count)
  % Labels as a 1-by-count cell of character vectors; one label is used for every element.
  if ischar(labels)
    labels = {labels};
  elseif isstring(labels)
    labels = cellstr(labels);
  elseif isnumeric(labels) || islogical(labels)
    labels = arrayfun(@(v) num2str(v), double(labels), 'UniformOutput', false);
  end
  if ~iscell(labels)
    error('Nelson:graph_algorithms:invalidLabels', _('Labels must be a character vector, a string array, a cell array of character vectors or a numeric vector.'));
  end
  labels = reshape(labels, 1, []);
  if numel(labels) == 1
    labels = repmat(labels, 1, count);
  end
  if numel(labels) ~= count
    error('Nelson:graph_algorithms:labelsCountMismatch', _('The number of labels must be 1 or the number of selected elements.'));
  end
  for k = 1:count
    if isnumeric(labels{k})
      labels{k} = num2str(labels{k});
    elseif isstring(labels{k})
      labels{k} = char(labels{k});
    end
  end
end
%=============================================================================
