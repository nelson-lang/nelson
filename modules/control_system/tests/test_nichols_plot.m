%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 4-->
% <--ADV-CLI MODE-->
%=============================================================================
H = tf([-4 48 -18 250 600], [1 30 282 525 60]);
f = figure('Visible', 'off');
nichols(H);
ax = gca();
asserts.isequal(numel(findobj(ax, 'Type', 'line')), 1);
asserts.isequal(ax.Title.String, _('Nichols Chart'));
asserts.isequal(ax.XLabel.String, _('Open-Loop Phase (deg)'));
asserts.isequal(ax.YLabel.String, _('Open-Loop Gain (dB)'));
l = findobj(ax, 'Type', 'line');
[mag, phase] = nichols(H);
asserts.istrue(norm(l.XData(:) - phase(:)) < 1e-9);
asserts.istrue(norm(l.YData(:) - 20 * log10(mag(:))) < 1e-9);
close(f);
%=============================================================================
% several models, line specifications and frequency range
f = figure('Visible', 'off');
nichols(H, 'r--', tf(1, [1 1 1]), 'g', {0.1, 100});
ax = gca();
asserts.isequal(numel(findobj(ax, 'Type', 'line')), 2);
close(f);
%=============================================================================
f = figure('Visible', 'off');
nichols(H, tf(1, [1 1 1]), logspace(-1, 2, 50));
ax = gca();
lines = findobj(ax, 'Type', 'line');
asserts.isequal(numel(lines), 2);
asserts.isequal(numel(lines(1).XData), 50);
close(f);
%=============================================================================
% one axes per input/output pair
sys = ss([-1 0; 0 -2], [1 0; 1 1], [1 0; 0 1], zeros(2));
f = figure('Visible', 'off');
nichols(sys);
asserts.isequal(numel(findobj(f, 'Type', 'axes')), 4);
close(f);
%=============================================================================
asserts.checkerror('nichols(tf(1, [1 1]), ''zz'')', _('invalid line specification.'));
%=============================================================================
