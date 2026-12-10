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
% A marked-up text ('tex' with markup, 'latex') is placed by its box: 'baseline'
% puts the bottom of the box on the anchor, as 'bottom' does, and 'cap' its top,
% as 'top' does. A plain text keeps its baseline and its capitals on the anchor.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 600 400]);
ax = axes(f, 'Units', 'pixels', 'Position', [50 50 500 300], 'XLim', [0 500], 'YLim', [0 300]);
%=============================================================================
function e = placedExtent(ax, str, interpreter, alignment)
  t = text(ax, 100, 150, str, 'FontSize', 20, 'Interpreter', interpreter, ...
    'VerticalAlignment', alignment);
  t.Units = 'pixels';
  e = t.Extent;
  delete(t);
end
%=============================================================================
markup = {'x^2', 'tex'; 'a_i', 'tex'; '\alpha', 'tex'; '$x^2$', 'latex'; ...
  '$\frac{a}{b}$', 'latex'; 'abc', 'latex'};
for k = 1:size(markup, 1)
  baseline = placedExtent(ax, markup{k, 1}, markup{k, 2}, 'baseline');
  bottom = placedExtent(ax, markup{k, 1}, markup{k, 2}, 'bottom');
  cap = placedExtent(ax, markup{k, 1}, markup{k, 2}, 'cap');
  top = placedExtent(ax, markup{k, 1}, markup{k, 2}, 'top');
  asserts.isapprox(baseline, bottom, 1e-9);
  asserts.isapprox(cap, top, 1e-9);
end
%=============================================================================
% reference values at 20 points: bottom of the box over the anchor, height
e = placedExtent(ax, '\alpha', 'tex', 'baseline');
asserts.istrue(abs(e(2) - 151) < 0.5);
asserts.istrue(abs(e(4) - 33.375) < 0.5);
e = placedExtent(ax, '$\frac{a}{b}$', 'latex', 'cap');
asserts.istrue(abs(e(2) - 85.625) < 0.5);
%=============================================================================
% a plain text keeps its baseline on the anchor
baseline = placedExtent(ax, 'abc', 'tex', 'baseline');
bottom = placedExtent(ax, 'abc', 'tex', 'bottom');
cap = placedExtent(ax, 'abc', 'tex', 'cap');
top = placedExtent(ax, 'abc', 'tex', 'top');
asserts.isequal(baseline(2), 145);
asserts.isequal(bottom(2), 151);
asserts.istrue(cap(2) > top(2));
close(f);
%=============================================================================
