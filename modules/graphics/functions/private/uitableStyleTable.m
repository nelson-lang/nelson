%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function configurations = uitableStyleTable(targets, indices, styles)
  % StyleConfigurations value: one row per style, numbered in the order the
  % styles were added.
  categories = {'cell', 'row', 'column', 'table'};
  if isempty(targets)
    configurations = table(categorical(cell(0, 1), categories), cell(0, 1), repmat(uistyle(), 0, 1), ...
    'VariableNames', {'Target', 'TargetIndex', 'Style'});
    return
  end
  rowNames = arrayfun(@num2str, (1:numel(targets)).', 'UniformOutput', false);
  configurations = table(categorical(targets(:), categories), indices(:), styles(:), ...
  'VariableNames', {'Target', 'TargetIndex', 'Style'}, 'RowNames', rowNames);
end
%=============================================================================
