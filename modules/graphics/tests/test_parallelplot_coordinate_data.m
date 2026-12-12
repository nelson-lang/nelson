%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% CoordinateData holds the indices of the columns drawn; Data keeps every column
f = figure('Visible', 'off');
data = magic(4);
p = parallelplot(f, data);
asserts.isequal(p.CoordinateData, [1 2 3 4]);
asserts.isequal(size(p.Data), [4 4]);
asserts.isequal(cellstr(p.CoordinateTickLabels), {'1'; '2'; '3'; '4'});
%=============================================================================
% new indices draw those columns, labeled by their indices
p.CoordinateData = [1 3];
asserts.isequal(p.CoordinateData, [1 3]);
asserts.isequal(size(p.Data), [4 4]);
asserts.isequal(cellstr(p.CoordinateTickLabels), {'1'; '3'});
% the axes drawing the chart is kept in its state
state = p.UserData;
asserts.isequal(numel(state.Axes.XTick), 2);
%=============================================================================
% an index out of the columns of the data is refused
asserts.isequal(p.CoordinateData, [1 3]);
asserts.checkerror('set(p, ''CoordinateData'', 5);', _('Value must be a vector of column indices of the data.'));
close(f);
%=============================================================================
% given at creation, the indices select the columns drawn
f = figure('Visible', 'off');
p = parallelplot(f, data, 'CoordinateData', [4 2]);
asserts.isequal(p.CoordinateData, [4 2]);
asserts.isequal(size(p.Data), [4 4]);
asserts.isequal(cellstr(p.CoordinateTickLabels), {'4'; '2'});
asserts.checkerror('parallelplot(f, data, ''CoordinateData'', [1 7]);', ...
  _('Value must be a vector of column indices of the data.'));
close(f);
%=============================================================================
% a table gives one index for each of its variables
f = figure('Visible', 'off');
t = array2table(magic(4), 'VariableNames', {'a', 'b', 'c', 'd'});
p = parallelplot(f, t);
asserts.isequal(p.CoordinateData, [1 2 3 4]);
asserts.isequal(p.CoordinateVariables, {'a', 'b', 'c', 'd'});
close(f);
%=============================================================================
