%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% Function plots (fplot, fimplicit, fcontour) are listed by an automatic legend,
% with their TeX function names.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
fplot(ax, @(x) x.^2/10);
hold(ax, 'on');
fimplicit(ax, @(x,y) x.^2+y.^2-1);
fcontour(ax, @(x,y) x.*y);
lg = legend(ax);
assert_isequal(numel(lg.String), 3);
assert_isequal(lg.String{1}, '{x}^{2}/{10}');
assert_isequal(lg.String{2}, '{x}^{2}+{y}^{2}-{1}');
assert_isequal(lg.String{3}, '{x} {y}');
close(f);
%=============================================================================
% A hidden handle stays out of the legend.
f = figure('Visible', 'off');
ax = axes(f);
fplot(ax, @(x) sin(x));
hold(ax, 'on');
fplot(ax, @(x) cos(x), 'HandleVisibility', 'off');
lg = legend(ax);
assert_isequal(numel(lg.String), 1);
assert_isequal(lg.String{1}, '{sin}({x})');
close(f);
%=============================================================================
