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
% With the TeX interpreter, a bare brace only groups: it is not drawn.
% An escaped brace draws a literal brace.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
t1 = text(ax, 0.1, 0.5, 'x^2+a', 'Units', 'pixels');
t2 = text(ax, 0.1, 0.2, '{x}^{2}+{a}', 'Units', 'pixels');
t3 = text(ax, 0.1, 0.8, '\{a\}', 'Units', 'pixels');
t4 = text(ax, 0.1, 0.9, '{a}', 'Units', 'pixels');
t5 = text(ax, 0.1, 0.7, 'a', 'Units', 'pixels');
drawnow();
assert_isequal(t2.Extent(3), t1.Extent(3));
% a group is markup: the text is laid out with a margin of a tenth of an em on each side
asserts.isapprox(t4.Extent(3), 9.83, 0, 0.05);
asserts.isapprox(t5.Extent(3), 8, 0, 0.05);
assert_istrue(t3.Extent(3) > t4.Extent(3));
% the String keeps the braces
assert_isequal(t2.String, '{x}^{2}+{a}');
%=============================================================================
% Without the TeX interpreter, braces are drawn.
t6 = text(ax, 0.1, 0.6, '{a}', 'Units', 'pixels', 'Interpreter', 'none');
drawnow();
assert_istrue(t6.Extent(3) > t5.Extent(3));
close(f);
%=============================================================================
