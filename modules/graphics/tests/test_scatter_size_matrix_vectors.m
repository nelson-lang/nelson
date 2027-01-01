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
close all
%=============================================================================
% A size matrix with vector data draws one series per column at the same places
x = [1 2 3];
y = [4 5 6];
sz = [10 40; 20 50; 30 60];
f = figure;
s = scatter(x, y, sz);
co = f.CurrentAxes.ColorOrder;
asserts.isequal(numel(s), 2);
asserts.isequal(s(1).XData(:), [1; 2; 3]);
asserts.isequal(s(2).XData(:), [1; 2; 3]);
asserts.isequal(s(2).YData(:), [4; 5; 6]);
asserts.isequal(s(1).SizeData(:), [10; 20; 30]);
asserts.isequal(s(2).SizeData(:), [40; 50; 60]);
asserts.isequal(s(1).CData, co(1, :));
asserts.isequal(s(2).CData, co(2, :));
%=============================================================================
% A matrix matching the number of points by its columns: one series per row
figure;
s = scatter(x, y, sz.', [1 0 0; 0 1 0], 'filled');
asserts.isequal(numel(s), 2);
asserts.isequal(s(2).XData(:), [1; 2; 3]);
asserts.isequal(s(2).SizeData(:), [40; 50; 60]);
asserts.isequal(s(2).CData, [0 1 0]);
%=============================================================================
figure;
s = scatter3(x, y, y + 1, sz);
asserts.isequal(numel(s), 2);
asserts.isequal(s(2).ZData(:), [5; 6; 7]);
asserts.isequal(s(2).SizeData(:), [40; 50; 60]);
%=============================================================================
% A matrix with no dimension matching the number of points is refused
asserts.checkerror('scatter([1 2 3], [4 5 6], ones(2, 2))', _('Size of S must match X, Y.'), 'Nelson:dimagree:sizeSMatchXY');
%=============================================================================
close all
%=============================================================================
