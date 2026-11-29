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
% The font units of an axes reach its title and its subtitle once they exist for the
% user; the ruler labels stay in points.
%=============================================================================
% a title made after the font units of the axes is in points
f = figure('Visible', 'off');
ax = axes('Parent', f, 'FontUnits', 'pixels');
assert_isapprox(ax.FontSize, 10 * 96 / 72, 1e-9);
h = title(ax, 'T');
assert_isequal(h.FontUnits, 'points');
assert_isapprox(h.FontSize, 11, 1e-9);
h.FontSize = 40;
assert_isequal(h.FontUnits, 'points');
assert_isequal(h.FontSize, 40);
close(f);
f = figure('Visible', 'off');
ax = axes('Parent', f);
ax.FontUnits = 'pixels';
h = title(ax, 'T', 'FontSize', 40);
assert_isequal(h.FontUnits, 'points');
assert_isequal(h.FontSize, 40);
close(f);
f = figure('Visible', 'off');
ax = axes('Parent', f);
ax.FontUnits = 'normalized';
h = title(ax, 'T');
assert_isequal(h.FontUnits, 'points');
assert_isapprox(h.FontSize, 11, 1e-6);
close(f);
%=============================================================================
% an existing title follows the font units of its axes, and keeps its size
f = figure('Visible', 'off');
ax = axes('Parent', f);
h = title(ax, 'T');
ax.FontUnits = 'pixels';
assert_isequal(h.FontUnits, 'pixels');
assert_isapprox(h.FontSize, 11 * 96 / 72, 1e-9);
h.FontSize = 40;
assert_isequal(h.FontUnits, 'pixels');
assert_isequal(h.FontSize, 40);
close(f);
f = figure('Visible', 'off');
ax = axes('Parent', f);
h = title(ax, 'T', 'FontSize', 40);
ax.FontUnits = 'pixels';
assert_isequal(h.FontUnits, 'pixels');
assert_isapprox(h.FontSize, 40 * 96 / 72, 1e-9);
ax.FontUnits = 'points';
assert_isequal(h.FontUnits, 'points');
assert_isapprox(h.FontSize, 40, 1e-9);
close(f);
f = figure('Visible', 'off');
ax = axes('Parent', f);
h = ax.Title;
s = subtitle(ax, 'S');
ax.FontUnits = 'pixels';
assert_isequal(h.FontUnits, 'pixels');
assert_isapprox(h.FontSize, 11 * 96 / 72, 1e-9);
assert_isequal(s.FontUnits, 'pixels');
assert_isapprox(s.FontSize, 11 * 96 / 72, 1e-9);
close(f);
%=============================================================================
% the ruler labels stay in points
f = figure('Visible', 'off');
ax = axes('Parent', f);
h = xlabel(ax, 'x', 'FontSize', 40);
ax.FontUnits = 'pixels';
assert_isequal(h.FontUnits, 'points');
assert_isequal(h.FontSize, 40);
h = ylabel(ax, 'y');
assert_isequal(h.FontUnits, 'points');
assert_isapprox(h.FontSize, 11, 1e-9);
close(f);
%=============================================================================
