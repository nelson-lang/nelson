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
y = [3 1 4 1 5 9 2 6 5 3 5];
F_REF = [0; 2; 3; 5; 6; 9; 10; 11] / 11;
X_REF = [1; 1; 2; 3; 4; 5; 6; 9];
f = figure('Visible', 'off');
%=============================================================================
% ecdf: a displayed call (no semicolon) plots, displays nothing and leaves ans alone
ans = 7;
ecdf(y)
asserts.isequal(ans, 7);
h = gca().Children;
asserts.isequal(numel(h), 1);
asserts.isequal(h.Type, 'stair');
asserts.isequal(h.XData(:), X_REF);
asserts.isapprox(h.YData(:), F_REF, 1e-14);
clf(f);
txt = evalc('ecdf(y)');
asserts.isequal(txt, '');
asserts.isequal(numel(gca().Children), 1);
clf(f);
ecdf(y, 'Bounds', 'on')
asserts.isequal(ans, 7);
asserts.isequal(numel(gca().Children), 3);
%=============================================================================
% ecdf: a quiet call plots too
clf(f);
ecdf(y);
asserts.isequal(ans, 7);
asserts.isequal(numel(gca().Children), 1);
%=============================================================================
% ecdf: with outputs, nothing is plotted
clf(f);
[F, X, FLO, FUP] = ecdf(y);
asserts.isequal(numel(f.Children), 0);
asserts.isapprox(F, F_REF, 1e-14);
asserts.isequal(X, X_REF);
asserts.isequal(size(FLO), [8 1]);
asserts.isequal(size(FUP), [8 1]);
F1 = ecdf(y);
asserts.isapprox(F1, F_REF, 1e-14);
asserts.isequal(numel(f.Children), 0);
%=============================================================================
% ksdensity: a displayed call plots the estimate, displays nothing and leaves ans alone
clf(f);
ksdensity(y)
asserts.isequal(ans, 7);
h = gca().Children;
asserts.isequal(numel(h), 1);
asserts.isequal(h.Type, 'line');
asserts.isequal(numel(h.XData), 100);
clf(f);
txt = evalc('ksdensity(y)');
asserts.isequal(txt, '');
asserts.isequal(numel(gca().Children), 1);
%=============================================================================
% ksdensity: with outputs, nothing is plotted and the outputs are the plotted values
plotted = gca().Children;
[d, xi, bw] = ksdensity(y);
asserts.isequal(numel(gca().Children), 1);
asserts.isequal(plotted.XData(:), xi(:));
asserts.isequal(plotted.YData(:), d(:));
asserts.istrue(isscalar(bw) && bw > 0);
clf(f);
d1 = ksdensity(y);
asserts.isequal(d1, d);
asserts.isequal(numel(f.Children), 0);
%=============================================================================
close(f);
%=============================================================================
