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
% A size vector with one value per point of a series applies to every series
m = [1 2; 3 4; 5 6];
figure;
s = scatter(m, m, [10 20 30]);
asserts.isequal(s(1).SizeData(:), [10; 20; 30]);
asserts.isequal(s(2).SizeData(:), [10; 20; 30]);
figure;
s = scatter3(m, m, m, [10; 20; 30]);
asserts.isequal(s(2).SizeData(:), [10; 20; 30]);
%=============================================================================
% A vector shared by the columns of a matrix
x = [1 2 3];
y = [1 6; 3 8; 2 7];
figure;
s = scatter(x, y);
asserts.isequal(numel(s), 2);
asserts.isequal(s(1).XData(:), [1; 2; 3]);
asserts.isequal(s(2).XData(:), [1; 2; 3]);
asserts.isequal(s(2).YData(:), [6; 8; 7]);
figure;
s = scatter(y, x, [10 20 30]);
asserts.isequal(numel(s), 2);
asserts.isequal(s(2).XData(:), [6; 8; 7]);
asserts.isequal(s(2).YData(:), [1; 2; 3]);
asserts.isequal(s(2).SizeData(:), [10; 20; 30]);
%=============================================================================
% A vector matching only the number of columns: one series per row
sz = y * 10;
figure;
s = scatter(x, y.', sz.', [1 0 0; 0 1 0]);
asserts.isequal(numel(s), 2);
asserts.isequal(s(2).XData(:), [1; 2; 3]);
asserts.isequal(s(2).YData(:), [6; 8; 7]);
asserts.isequal(s(2).SizeData(:), [60; 80; 70]);
asserts.isequal(s(2).CData, [0 1 0]);
%=============================================================================
% A square matrix gives one series per column
figure;
s = scatter([1 2], [1 2; 3 4]);
asserts.isequal(s(2).YData(:), [2; 4]);
%=============================================================================
figure;
s = scatter3(x, y, y + 1);
asserts.isequal(numel(s), 2);
asserts.isequal(s(2).XData(:), [1; 2; 3]);
asserts.isequal(s(2).ZData(:), [7; 9; 8]);
figure;
s = scatter3(x, x, y.', 20);
asserts.isequal(numel(s), 2);
asserts.isequal(s(2).YData(:), [1; 2; 3]);
asserts.isequal(s(2).ZData(:), [6; 8; 7]);
%=============================================================================
% Lengths that match no dimension are still refused
asserts.checkerror('scatter([1 2 3 4], y)', _('X and Y must be the same length.'), 'Nelson:dimagree:xYLength');
asserts.checkerror('scatter(m, m, [1 2])', _('Size of S must match X, Y.'), 'Nelson:dimagree:sizeSMatchXY');
%=============================================================================
close all
%=============================================================================
