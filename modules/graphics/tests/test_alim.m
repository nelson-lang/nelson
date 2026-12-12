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
assert_isequal(alim(), [0 1]);
assert_isequal(numel(f.Children), 1);
ax = gca();
assert_isequal(ax.ALimMode, 'auto');
alim([0.2 0.8]);
assert_isequal(ax.ALim, [0.2 0.8]);
assert_isequal(ax.ALimMode, 'manual');
assert_isequal(alim('mode'), 'manual');
alim('auto');
assert_isequal(ax.ALimMode, 'auto');
alim("manual");
assert_isequal(alim('mode'), 'manual');
alim(ax, [1 3]);
assert_isequal(alim(ax), [1 3]);
alim([0 Inf]);
assert_isequal(alim(), [0 Inf]);
%=============================================================================
% automatic limits follow the alpha data
[X, Y, Z] = peaks(10);
s = surf(ax, X, Y, Z, 'AlphaData', Z + 10, 'FaceAlpha', 'flat');
alim(ax, 'auto');
drawnow();
assert_isapprox(alim(ax), [min(Z(:)) max(Z(:))] + 10, 1e-12);
%=============================================================================
% only scaled alpha data sets the automatic limits; a single value is widened by one
cla(ax, 'reset');
surface(ax, peaks(4));
assert_isequal(ax.ALim, [0 2]);
cla(ax, 'reset');
surface(ax, peaks(4), 'AlphaData', 0.5, 'FaceAlpha', 'flat');
assert_isapprox(ax.ALim, [-0.5 1.5], 1e-12);
cla(ax, 'reset');
surface(ax, peaks(4), 'AlphaData', 0.5, 'AlphaDataMapping', 'none', 'FaceAlpha', 'flat');
assert_isequal(ax.ALim, [0 1]);
cla(ax, 'reset');
surface(ax, peaks(4), 'AlphaData', [0 1; 2 3]);
assert_isequal(ax.ALim, [0 3]);
cla(ax, 'reset');
patch(ax, [0 1 1], [0 0 1], 'r');
assert_isequal(ax.ALim, [0 1]);
cla(ax, 'reset');
patch(ax, [0 1 1], [0 0 1], 'r', 'FaceVertexAlphaData', 0.3);
assert_isapprox(ax.ALim, [-0.7 1.3], 1e-12);
cla(ax, 'reset');
image(ax, magic(3));
assert_isequal(ax.ALim, [0 1]);
cla(ax, 'reset');
image(ax, magic(3), 'AlphaData', 0.4, 'AlphaDataMapping', 'scaled');
assert_isapprox(ax.ALim, [-0.6 1.4], 1e-12);
cla(ax, 'reset');
plot(ax, 1:3);
assert_isequal(ax.ALim, [0 1]);
%=============================================================================
% a scatter counts only while a marker alpha is 'flat'
cla(ax, 'reset');
scatter(ax, 1:3, 1:3, 'filled', 'AlphaData', [0.2 0.5 0.9]);
assert_isequal(ax.ALim, [0 1]);
cla(ax, 'reset');
scatter(ax, 1:3, 1:3, 'filled', 'AlphaData', [0.2 0.5 0.9], 'MarkerFaceAlpha', 'flat');
assert_isapprox(ax.ALim, [0.2 0.9], 1e-12);
cla(ax, 'reset');
hold(ax, 'on');
surface(ax, peaks(4));
patch(ax, [0 1 1], [0 0 1], 'r', 'FaceVertexAlphaData', 0.3, 'FaceAlpha', 'flat');
assert_isapprox(ax.ALim, [0.3 1], 1e-12);
hold(ax, 'off');
%=============================================================================
msg = _('Limits must be a two-element numeric vector, increasing, with a finite lower bound.');
assert_checkerror('alim([3 1])', msg, 'Nelson:alim:invalidLimits');
assert_checkerror('alim([1 2 3])', msg, 'Nelson:alim:invalidLimits');
assert_checkerror('alim(''bogus'')', _('Mode must be ''auto'' or ''manual''.'), 'Nelson:alim:invalidMode');
assert_checkerror('a = alim([0 1]);', _('Invalid output argument.'), 'Nelson:graphics:invalidOutputArgument');
close(f);
%=============================================================================
