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
f = figure('Visible', 'off');
ax = axes(f);
assert_isequal(linestyleorder(ax), '-');
linestyleorder(ax, 'mixedstyles');
assert_isequal(ax.LineStyleOrder, {'-'; '--'; '-.'; ':'});
s = linestyleorder(ax, 'mixedmarkers');
assert_isequal(s, {'-o'; '-*'; '-^'; '-x'; '-s'; '-p'; '-d'});
linestyleorder(ax, ["-" "--"]);
assert_isequal(ax.LineStyleOrder, {'-'; '--'});
linestyleorder(ax, 'MixedStyles');
assert_isequal(numel(ax.LineStyleOrder), 4);
linestyleorder('mixedstyles');
assert_isequal(numel(gca().LineStyleOrder), 4);
%=============================================================================
% markers of the order go to the lines, as the reference does
f2 = figure('Visible', 'off');
ax2 = axes(f2);
hold(ax2, 'on');
ax2.ColorOrder = [1 0 0; 0 0 1];
ax2.LineStyleCyclingMethod = 'aftercolor';
ax2.LineStyleOrder = {'-o', '--*', ':', 'x'};
h = plot(ax2, rand(3, 5));
assert_isequal(get(h, 'LineStyle')', {'-', '-', '--', '--', ':'});
assert_isequal(get(h, 'Marker')', {'o', 'o', '*', '*', 'none'});
% a new order restyles the lines, markers included
ax2.LineStyleOrder = {'-s', '--d'};
assert_isequal(get(h, 'Marker')', {'square', 'square', 'diamond', 'diamond', 'square'});
ax2.LineStyleOrder = {'-', '--'};
assert_isequal(get(h, 'Marker')', {'none', 'none', 'none', 'none', 'none'});
% a marker given by the caller stays; a line specification leaves no marker
hm = plot(ax2, rand(3, 1), 'Marker', '^');
ax2.LineStyleOrder = {'-o'};
assert_isequal(hm.Marker, '^');
hl = plot(ax2, rand(3, 1), 'r--');
assert_isequal(hl.Marker, 'none');
assert_isequal(hl.LineStyleMode, 'manual');
% a marker alone draws no line
ax3 = axes(figure('Visible', 'off'));
ax3.LineStyleOrder = 'o';
hold(ax3, 'on');
h3 = plot(ax3, 1:3);
assert_isequal(h3.LineStyle, 'none');
assert_isequal(h3.Marker, 'o');
%=============================================================================
msg = _('Line styles must be ''mixedstyles'', ''mixedmarkers'' or line and marker specifiers.');
assert_checkerror('linestyleorder(ax, ''foo'');', msg, 'Nelson:linestyleorder:invalidStyles');
assert_checkerror('linestyleorder(ax, {''-'', ''zz''});', msg, 'Nelson:linestyleorder:invalidStyles');
assert_checkerror('linestyleorder(ax, ''mixedstylesmarkers'');', msg, 'Nelson:linestyleorder:invalidStyles');
assert_checkerror('linestyleorder(ax, ''mixedstyles'', 1);', _('Too many input arguments.'));
propertyMsg = sprintf('%s
%s', sprintf(_('Got error for property: %s'), 'LineStyleOrder'), ...
  _('LineStyleOrder entries must be a line style, a marker, or both.'));
assert_checkerror('ax.LineStyleOrder = {''-r''};', propertyMsg, 'Nelson:graphics:propertyError');
assert_checkerror('ax.LineStyleOrder = {''none''};', propertyMsg, 'Nelson:graphics:propertyError');
assert_checkerror('ax.LineStyleOrder = {''-|''};', propertyMsg, 'Nelson:graphics:propertyError');
close all
%=============================================================================
