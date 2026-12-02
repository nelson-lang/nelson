%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [targets, indices, styles] = uitableStyleEntries(t)
  % Columns of the StyleConfigurations table of t: target names (cell of
  % texts), target indices (cell) and styles (uistyle column).
  configurations = get(t, 'StyleConfigurations');
  if height(configurations) == 0
    targets = cell(0, 1);
    indices = cell(0, 1);
    styles = [];
    return
  end
  targets = cellstr(configurations.Target);
  indices = configurations.TargetIndex;
  styles = configurations.Style;
end
%=============================================================================
