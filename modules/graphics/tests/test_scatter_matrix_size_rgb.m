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
% A size matrix of the data size gives each column its own sizes
m = [1 2; 3 4; 5 6];
sz = m * 10;
figure;
s = scatter(m, m, sz);
asserts.isequal(s(1).SizeData(:), sz(:, 1));
asserts.isequal(s(2).SizeData(:), sz(:, 2));
figure;
s = scatter3(m, m, m, sz, 'filled');
asserts.isequal(s(1).SizeData(:), sz(:, 1));
asserts.isequal(s(2).SizeData(:), sz(:, 2));
%=============================================================================
% An RGB matrix with one row per column gives each column its own row
C = [1 0 0; 0 1 0];
figure;
s = scatter(m, m, 20, C);
asserts.isequal(s(1).CData, C(1, :));
asserts.isequal(s(2).CData, C(2, :));
asserts.isequal(s(2).CDataMode, 'manual');
figure;
s = scatter3(m, m, m, sz, C, 'filled');
asserts.isequal(s(1).CData, C(1, :));
asserts.isequal(s(2).CData, C(2, :));
asserts.isequal(s(2).SizeData(:), sz(:, 2));
figure;
s = scatter(m, m, [], C, 'x');
asserts.isequal(s(1).CData, C(1, :));
asserts.isequal(s(2).CData, C(2, :));
%=============================================================================
% Three columns and a 3-by-3 matrix: rows are still columns of the data
n = [1 2 3; 4 5 6; 7 8 9];
C3 = [1 0 0; 0 1 0; 0 0 1];
figure;
s = scatter(n, n, 20, C3);
asserts.isequal(s(3).CData, [0 0 1]);
%=============================================================================
% One color for every column is kept
figure;
s = scatter(n, n, 20, [0 1 1]);
asserts.isequal(s(1).CData, [0 1 1]);
asserts.isequal(s(3).CData, [0 1 1]);
%=============================================================================
% Vector data keeps one RGB row per point
figure;
s = scatter([1 2], [3 4], 20, C);
asserts.isequal(s.CData, C);
%=============================================================================
% Name-value pairs are set as given on every series
figure;
s = scatter(n, n, 'CData', C3, 'SizeData', [10 20 30]);
asserts.isequal(s(2).CData, C3);
asserts.isequal(s(2).SizeData(:), [10; 20; 30]);
%=============================================================================
close all
%=============================================================================
