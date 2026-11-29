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
% A ruler reports the power of ten shared by its tick labels (Exponent), and takes the
% one the user gives: 0 writes the values in full.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f);
plot(ax, (1:10) * 1e5, (1:10) * 1e5);
drawnow();
ry = ax.YAxis;
rx = ax.XAxis;
assert_isequal(ry.Exponent, 5);
assert_isequal(ry.ExponentMode, 'auto');
assert_isequal(rx.Exponent, 5);
labels = ax.YTickLabel;
assert_isequal(labels{end}, '10');
ax.Units = 'pixels';
withPower = ax.TightInset;
%=============================================================================
% the exponent given by the user
ry.Exponent = 3;
drawnow();
assert_isequal(ry.Exponent, 3);
assert_isequal(ry.ExponentMode, 'manual');
labels = ax.YTickLabel;
assert_isequal(labels{1}, '100');
assert_isequal(labels{end}, '1000');
% the x ruler keeps its own
assert_isequal(rx.Exponent, 5);
assert_isequal(rx.ExponentMode, 'auto');
labels = ax.XTickLabel;
assert_isequal(labels{end}, '10');
% no exponent: each value with its own power from a million on, and no room for a
% common power above the ruler
ry.Exponent = 0;
drawnow();
labels = ax.YTickLabel;
assert_isequal(labels{1}, '1\times10^{5}');
assert_isequal(labels{end}, '1\times10^{6}');
inFull = ax.TightInset;
assert_istrue(inFull(4) < withPower(4) - 6);
assert_istrue(inFull(1) > withPower(1) + 15);
% back to the automatic one
ry.ExponentMode = 'auto';
drawnow();
assert_isequal(ry.Exponent, 5);
labels = ax.YTickLabel;
assert_isequal(labels{end}, '10');
close(f);
%=============================================================================
% values under a million are written with all their digits
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f);
plot(ax, [0 1], [0 500000]);
ax.YAxis.Exponent = 0;
drawnow();
assert_isequal(ax.YTickLabel, {'0'; '50000'; '100000'; '150000'; '200000'; '250000'; ...
  '300000'; '350000'; '400000'; '450000'; '500000'});
% a new plot resets the rulers of the axes it replaces the content of
plot(ax, [0 1], [0 0.001]);
drawnow();
assert_isequal(ax.YAxis.ExponentMode, 'auto');
ax.YAxis.Exponent = 0;
drawnow();
assert_isequal(ax.YAxis.ExponentMode, 'manual');
labels = ax.YTickLabel;
assert_isequal(labels{2}, '0.0001');
assert_isequal(labels{end}, '0.001');
% a negative exponent scales the labels up
ax.YAxis.Exponent = -4;
drawnow();
labels = ax.YTickLabel;
assert_isequal(labels{2}, '1');
assert_isequal(labels{end}, '10');
close(f);
%=============================================================================
% plain values have no exponent
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f);
plot(ax, 1:10, 1:10);
drawnow();
assert_isequal(ax.YAxis.Exponent, 0);
assert_isequal(ax.YAxis.ExponentMode, 'auto');
assert_isequal(ax.XAxis.Exponent, 0);
close(f);
%=============================================================================
