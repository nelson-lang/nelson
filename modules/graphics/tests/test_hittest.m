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
% hittest(fig): the object a click would hit at the last pointer position of
% the figure, the figure itself when there is none.
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f, 'Units', 'pixels', 'Position', [40 40 320 200], ...
  'XLim', [0 10], 'YLim', [0 10]);
l = line(ax, [0 10], [5 5], 'LineWidth', 3);
drawnow();
assert_isequal(hittest(f), f);
nelson.graphics.internal.figureMouseEvent(f, 'motion', [200 140], 'web');
assert_isequal(hittest(f), l);
nelson.graphics.internal.figureMouseEvent(f, 'motion', [200 60], 'web');
assert_isequal(hittest(f), ax);
nelson.graphics.internal.figureMouseEvent(f, 'motion', [10 10], 'web');
assert_isequal(hittest(f), f);
% the rules of a click apply
nelson.graphics.internal.figureMouseEvent(f, 'motion', [200 140], 'web');
l.HitTest = 'off';
assert_isequal(hittest(f), ax);
l.HitTest = 'on';
l.Visible = 'off';
assert_isequal(hittest(f), ax);
%=============================================================================
assert_checkerror('hittest(ax)', _('Figure object expected.'));
assert_checkerror('hittest()', _('Not enough input arguments.'));
close(f);
%=============================================================================
