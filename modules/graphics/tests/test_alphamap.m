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
m = alphamap();
assert_isequal(size(m), [1 64]);
% the default map is a ramp rounded to four decimals
defaultMap = round(linspace(0, 1, 64) * 1e4) / 1e4;
assert_isapprox(m, defaultMap, 0, 1e-15);
assert_isequal(f.Alphamap, m);
%=============================================================================
% named maps take the length of the current one unless given
alphamap('rampdown');
assert_isequal(alphamap(), linspace(1, 0, 64));
alphamap('rampup', 10);
assert_isapprox(alphamap(), linspace(0, 1, 10), 1e-15);
alphamap('vup', 7);
assert_isapprox(alphamap(), [0 1/3 2/3 1 1 0.5 0], 1e-15);
alphamap('vdown', 6);
assert_isapprox(alphamap(), [1 0.5 0 0 0.5 1], 1e-15);
alphamap('vup');
assert_isequal(numel(alphamap()), 6);
alphamap('rampup', 8);
alphamap('spin', 3);
assert_isapprox(alphamap(), [3 4 5 6 7 0 1 2] / 7, 1e-15);
alphamap('rampup', 8);
alphamap('spin');
assert_isapprox(alphamap(), [1 2 3 4 5 6 7 0] / 7, 1e-15);
alphamap('default');
assert_isequal(numel(alphamap()), 64);
alphamap('increase');
m = alphamap();
assert_isapprox(m(1:2), [0.1, 0.1159], 0, 1e-12);
assert_isequal(m(end), 1);
alphamap('default');
alphamap('decrease', 0.2);
m = alphamap();
assert_isequal(m(1:3), [0 0 0]);
assert_isapprox(m(end), 0.8, 1e-15);
alphamap('rampup', 0);
assert_isequal(size(alphamap()), [1 0]);
alphamap('rampup', 1);
assert_isequal(alphamap(), 1);
alphamap('rampup', 2.5);
assert_isequal(alphamap(), [0 1]);
%=============================================================================
% the figure passes its map to its axes; an axes keeps its own
ax2 = axes(f);
alphamap(ax, [1 1]);
alphamap([0 0.5]);
assert_isequal(f.Alphamap, [0 0.5]);
assert_isequal(ax.Alphamap, [0 0.5]);
assert_isequal(ax2.Alphamap, [0 0.5]);
alphamap(ax, 'rampdown', 4);
assert_isapprox(ax.Alphamap, [1 2/3 1/3 0], 1e-15);
assert_isequal(f.Alphamap, [0 0.5]);
assert_isapprox(alphamap(ax), [1 2/3 1/3 0], 1e-15);
assert_isequal(alphamap(f), [0 0.5]);
alphamap(f, [0.2 0.4]);
assert_isequal(ax.Alphamap, [0.2 0.4]);
%=============================================================================
% with an output, a named map is returned and nothing is set
m = alphamap(ax, 'vup', 5);
assert_isequal(m, [0 0.5 1 1 0]);
assert_isequal(ax.Alphamap, [0.2 0.4]);
m = alphamap('rampdown');
assert_isequal(m, [1 0]);
assert_isequal(f.Alphamap, [0.2 0.4]);
alphamap([0.1; 0.2]);
assert_isequal(f.Alphamap(:)', [0.1 0.2]);
%=============================================================================
% a map given to the figure itself reaches its axes; a new axes takes it too
ax.Alphamap = [1 1 1];
f.Alphamap = [0 0.25 0.5];
assert_isequal(ax.Alphamap, [0 0.25 0.5]);
assert_isequal(ax2.Alphamap, [0 0.25 0.5]);
p = uipanel(f);
ax3 = axes(p);
f.Alphamap = [0.5 1];
assert_isequal(ax3.Alphamap, [0.5 1]);
ax4 = axes(f);
assert_isequal(ax4.Alphamap, [0.5 1]);
f.Alphamap = zeros(1, 0);
assert_isequal(size(f.Alphamap), [1 0]);
ax.Alphamap = zeros(1, 0);
assert_isequal(size(ax.Alphamap), [1 0]);
assert_checkerror('f.Alphamap = [];', _('Value must be a vector.'), 'Nelson:validators:mustBeVector');
%=============================================================================
% a figure without axes keeps its map without gaining one
f2 = figure('Visible', 'off');
m = alphamap();
assert_isequal(numel(m), 64);
alphamap([0 1]);
assert_isequal(f2.Alphamap, [0 1]);
assert_isequal(numel(f2.Children), 0);
%=============================================================================
assert_checkerror('alphamap(''bogus'')', _('Unknown alphamap name: ''bogus''.'), 'Nelson:alphamap:unknownName');
assert_checkerror('alphamap(''RAMPUP'')', _('Unknown alphamap name: ''RAMPUP''.'), 'Nelson:alphamap:unknownName');
assert_checkerror('alphamap([])', _('Alphamap must be a numeric vector.'), 'Nelson:alphamap:invalidMap');
close(f2);
close(f);
%=============================================================================
% the axes map decides the drawing: a red image at alpha 0.75 over white
f = figure('Visible', 'off', 'Position', [100 100 200 200], 'Color', 'w');
ax = axes(f, 'Position', [0 0 1 1], 'Color', 'w');
axis(ax, 'off');
im = image(ax, repmat(reshape([1 0 0], 1, 1, 3), 10, 10));
im.AlphaData = 0.75 * ones(10);
im.AlphaDataMapping = 'scaled';
ax.ALim = [0 1];
f.Alphamap = [0 0 0 0];
fr = getframe(f);
pixel = double(squeeze(fr.cdata(round(end / 2), round(end / 2), :)))';
assert_isequal(pixel, [255 255 255]);
ax.Alphamap = [1 1 1 1];
fr = getframe(f);
pixel = double(squeeze(fr.cdata(round(end / 2), round(end / 2), :)))';
assert_isequal(pixel, [255 0 0]);
close(f);
%=============================================================================
