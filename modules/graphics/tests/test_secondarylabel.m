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
% x/y/zsecondarylabel: a text past the end of each ruler, hidden from the handle lists
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, 1:10);
h = ax.XAxis.SecondaryLabel;
assert_isequal(h.Type, 'text');
assert_isequal(char(h.HandleVisibility), 'off');
assert_isequal(h.String, '');
assert_isequal(char(h.Visible), 'on');
assert_isequal(h.HorizontalAlignment, 'right');
assert_isequal(h.VerticalAlignment, 'top');
assert_isequal(h.FontSize, ax.FontSize);
y = ax.YAxis.SecondaryLabel;
assert_isequal(y.HorizontalAlignment, 'left');
assert_isequal(y.VerticalAlignment, 'bottom');
assert_isequal(ax.ZAxis.SecondaryLabel.Type, 'text');
assert_isequal(numel(ax.Children), 1);
%=============================================================================
xsecondarylabel(ax, 'mm');
assert_isequal(h.String, 'mm');
ysecondarylabel(ax, 'kg');
assert_isequal(y.String, 'kg');
zsecondarylabel(ax, 'zz');
assert_isequal(ax.ZAxis.SecondaryLabel.String, 'zz');
% the current axes, a string, a string vector, a number
set(groot, 'CurrentFigure', f);
xsecondarylabel("cur");
assert_isequal(h.String, 'cur');
xsecondarylabel(ax, ["a", "b"]);
assert_isequal(h.String, {'a'; 'b'});
xsecondarylabel(ax, 5);
assert_isequal(h.String, '5');
% visibility alone, or with the label
xsecondarylabel(ax, 'Visible', 'off');
assert_isequal(char(h.Visible), 'off');
assert_isequal(h.String, '5');
xsecondarylabel(ax, 'A');
assert_isequal(char(h.Visible), 'on');
xsecondarylabel(ax, 'B', 'Visible', 'off');
assert_isequal(char(h.Visible), 'off');
assert_isequal(h.String, 'B');
xsecondarylabel('Visible', true);
assert_isequal(char(h.Visible), 'on');
% 'auto' gives the end of the ruler back to the axes
xsecondarylabel(ax, 'auto');
assert_isequal(h.String, '');
assert_isequal(char(h.Visible), 'on');
%=============================================================================
% room is kept for the label under the x ruler, none when it is hidden
xsecondarylabel(ax, 'auto');
ysecondarylabel(ax, 'auto');
drawnow();
base = ax.TightInset;
xsecondarylabel(ax, 'mm');
drawnow();
withLabel = ax.TightInset;
assert_istrue(withLabel(2) > base(2));
xsecondarylabel(ax, 'Visible', 'off');
drawnow();
assert_isapprox(ax.TightInset, base, 1e-12);
% a hidden label hides the exponent too
xsecondarylabel(ax, 'auto');
plot(ax, (1:10) * 1e4, (1:10) * 1e4);
drawnow();
withExponent = ax.TightInset;
ysecondarylabel(ax, 'Visible', 'off');
drawnow();
withoutExponent = ax.TightInset;
assert_istrue(withoutExponent(4) < withExponent(4));
%=============================================================================
% several axes at once
ax2 = axes(figure('Visible', 'off'));
xsecondarylabel([ax ax2], 'both');
assert_isequal(ax.XAxis.SecondaryLabel.String, 'both');
assert_isequal(ax2.XAxis.SecondaryLabel.String, 'both');
% the right ruler of two y-axes
yyaxis(ax2, 'right');
ysecondarylabel(ax2, 'R');
assert_isequal(ax2.YAxis(2).SecondaryLabel.String, 'R');
assert_isequal(ax2.YAxis(1).SecondaryLabel.String, '');
yyaxis(ax2, 'left');
ysecondarylabel(ax2, 'L');
assert_isequal(ax2.YAxis(1).SecondaryLabel.String, 'L');
assert_isequal(ax2.YAxis(2).SecondaryLabel.String, 'R');
%=============================================================================
% a new plot and cla reset start from empty labels, cla keeps them
xsecondarylabel(ax, 'mm');
ysecondarylabel(ax, 'Visible', 'off');
cla(ax);
assert_isequal(ax.XAxis.SecondaryLabel.String, 'mm');
assert_isequal(char(ax.YAxis.SecondaryLabel.Visible), 'off');
cla(ax, 'reset');
assert_isequal(ax.XAxis.SecondaryLabel.String, '');
assert_isequal(char(ax.YAxis.SecondaryLabel.Visible), 'on');
xsecondarylabel(ax, 'mm');
plot(ax, 1:3);
assert_isequal(ax.XAxis.SecondaryLabel.String, '');
%=============================================================================
assert_checkerror('xsecondarylabel()', _('Not enough input arguments.'));
assert_checkerror('xsecondarylabel(ax)', 'Not enough input arguments.', 'Nelson:secondarylabel:notEnoughInputs');
msg = 'Visible option must be ''on'' or ''off''.';
assert_checkerror('xsecondarylabel(ax, ''Visible'', ''maybe'')', msg, 'Nelson:secondarylabel:invalidVisible');
msg = 'Invalid parameter/value pair arguments.';
assert_checkerror('xsecondarylabel(ax, ''a'', ''b'')', msg, 'Nelson:secondarylabel:invalidArguments');
msg = 'Target must be an axes object or an array of axes objects.';
assert_checkerror('xsecondarylabel(f, ''a'')', msg, 'Nelson:secondarylabel:invalidAxes');
close all
%=============================================================================
