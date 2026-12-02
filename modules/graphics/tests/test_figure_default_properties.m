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
% Defaults held by a figure or a panel apply to the objects created inside and survive a plot.
%=============================================================================
bg = [0.08 0.09 0.11];
gr = [0.6 0.6 0.6];
themeColor = [0.129411764705882 0.129411764705882 0.129411764705882];
%=============================================================================
f = figure('Visible', 'off');
set(f, 'DefaultAxesColor', bg, 'DefaultAxesXColor', gr, 'DefaultAxesGridColor', gr, ...
  'DefaultAxesGridAlpha', 0.3, 'DefaultAxesFontSize', 12);
ax = axes('Parent', f);
assert_isequal(ax.Color, bg);
assert_isequal(ax.XColor, gr);
assert_isequal(ax.XColorMode, 'auto');
assert_isapprox(ax.YColor, themeColor, 1e-9);
assert_isequal(ax.GridColor, gr);
assert_isequal(ax.GridAlpha, 0.3);
assert_isequal(ax.FontSize, 12);
assert_isequal(ax.FontSizeMode, 'auto');
plot(ax, 1:3);
assert_isequal(ax.Color, bg);
assert_isequal(ax.XColor, gr);
assert_isequal(ax.GridColor, gr);
assert_isequal(ax.GridAlpha, 0.3);
assert_isequal(ax.FontSize, 12);
assert_isequal(ax.XLim, [1 3]);
assert_isequal(ax.XLimMode, 'auto');
% the figure answers with its own default, else with the one of the root
assert_isequal(get(f, 'DefaultAxesColor'), bg);
set(f, 'DefaultAxesColor', 'remove');
assert_isequal(get(f, 'DefaultAxesColor'), [1 1 1]);
plot(ax, 1:3);
assert_isequal(ax.Color, [1 1 1]);
assert_isequal(ax.XColor, gr);
close(f);
%=============================================================================
% plot into a new figure: the axes made on demand takes the defaults
f = figure('Visible', 'off');
set(f, 'DefaultAxesColor', bg);
plot(1:3);
ax = gca();
assert_isequal(ax.Color, bg);
plot(1:4);
assert_isequal(ax.Color, bg);
close(f);
%=============================================================================
% a default set after the axes is created comes with the next reset
f = figure('Visible', 'off');
ax = axes('Parent', f);
set(f, 'DefaultAxesXColor', gr, 'DefaultAxesColor', bg);
assert_isequal(ax.Color, [1 1 1]);
plot(ax, 1:3);
assert_isequal(ax.Color, bg);
assert_isequal(ax.XColor, gr);
close(f);
%=============================================================================
% a value given to the axes wins over the default
f = figure('Visible', 'off');
set(f, 'DefaultAxesColor', bg);
ax = axes('Parent', f, 'Color', [1 0 0]);
assert_isequal(ax.Color, [1 0 0]);
close(f);
%=============================================================================
% defaults given when the figure is created
f = figure('Visible', 'off', 'DefaultAxesColor', bg);
ax = axes('Parent', f);
assert_isequal(ax.Color, bg);
close(f);
%=============================================================================
% the nearest holder wins: panel, then figure, then root
set(groot, 'DefaultAxesColor', [1 0 0]);
f = figure('Visible', 'off');
set(f, 'DefaultAxesColor', bg);
ax = axes('Parent', f);
assert_isequal(ax.Color, bg);
p = uipanel('Parent', f);
set(p, 'DefaultAxesLineWidth', 2);
ax = axes('Parent', p);
assert_isequal(ax.Color, bg);
assert_isequal(ax.LineWidth, 2);
plot(ax, 1:3);
assert_isequal(ax.Color, bg);
assert_isequal(ax.LineWidth, 2);
close(f);
f = figure('Visible', 'off');
ax = axes('Parent', f);
assert_isequal(ax.Color, [1 0 0]);
assert_isequal(get(f, 'DefaultAxesColor'), [1 0 0]);
close(f);
set(groot, 'DefaultAxesColor', 'remove');
%=============================================================================
% defaults of other object types
f = figure('Visible', 'off');
set(f, 'DefaultLineLineWidth', 3, 'DefaultTextColor', [1 0 0]);
ax = axes('Parent', f);
h = plot(ax, 1:3);
assert_isequal(h.LineWidth, 3);
h = line(ax, 1:3, 1:3);
assert_isequal(h.LineWidth, 3);
t = text(ax, 1, 1, 'a');
assert_isequal(t.Color, [1 0 0]);
close(f);
%=============================================================================
% a default color stays when the theme of the figure changes
f = figure('Visible', 'off');
set(f, 'DefaultAxesXColor', gr);
ax = axes('Parent', f);
f.Theme = 'dark';
assert_isequal(ax.XColor, gr);
assert_isequal(ax.XColorMode, 'auto');
assert_isapprox(ax.Color, [0.070588235294118 0.070588235294118 0.070588235294118], 1e-9);
close(f);
%=============================================================================
% a default color of the root is not replaced by the theme
set(groot, 'DefaultAxesXColor', gr, 'DefaultAxesGridColor', gr);
f = figure('Visible', 'off');
ax = axes('Parent', f);
assert_isequal(ax.XColor, gr);
assert_isequal(ax.GridColor, gr);
plot(ax, 1:3);
assert_isequal(ax.XColor, gr);
close(f);
set(groot, 'DefaultAxesXColor', 'remove', 'DefaultAxesGridColor', 'remove');
f = figure('Visible', 'off');
ax = axes('Parent', f);
assert_isapprox(ax.XColor, themeColor, 1e-9);
close(f);
%=============================================================================
% a wrong name or value is refused when the default is set
f = figure('Visible', 'off');
assert_checkerror('set(f, ''DefaultAxesFoo'', 1)', _('Unrecognized default property: DefaultAxesFoo'));
assert_checkerror('set(f, ''DefaultFooColor'', 1)', _('Unrecognized default property: DefaultFooColor'));
ok = true;
try
  set(f, 'DefaultAxesColor', 'notacolor');
  ok = false;
catch
end
assert_istrue(ok);
close(f);
%=============================================================================
