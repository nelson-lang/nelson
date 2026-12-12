%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function idx = graphPlotEdgeIndex(value, m)
  % Edge indices (column) from indices or a logical vector with one value per edge.
  if islogical(value)
    if numel(value) ~= m
      error('Nelson:graph_algorithms:invalidEdgeIndices', _('Edge indices must be positive integers not larger than the number of edges, or a logical vector with one value per edge.'));
    end
    idx = find(value(:));
    return
  end
  if ~isnumeric(value)
    error('Nelson:graph_algorithms:invalidEdgeIndices', _('Edge indices must be positive integers not larger than the number of edges, or a logical vector with one value per edge.'));
  end
  idx = double(value(:));
  if any(idx < 1 | idx > m | idx ~= fix(idx))
    error('Nelson:graph_algorithms:invalidEdgeIndices', _('Edge indices must be positive integers not larger than the number of edges, or a logical vector with one value per edge.'));
  end
end
%=============================================================================
