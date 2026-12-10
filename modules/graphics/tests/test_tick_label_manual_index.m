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
% A manual tick label goes with the tick of its index: the label of a tick
% outside the limits is not drawn and does not move the next labels.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
plot(ax, 1:10, 1:10);
set(ax, 'XTick', [0 pi 2*pi 3*pi]);
% the first tick is outside the limits: its label is not drawn
set(ax, 'XTickLabel', {'WWWW', '', '', ''});
withHidden = getframe(f);
set(ax, 'XTickLabel', {'', '', '', ''});
withoutLabels = getframe(f);
assert_isequal(withHidden.cdata, withoutLabels.cdata);
% the last label goes with the last tick, which is shown
set(ax, 'XTickLabel', {'', '', '', 'WWWW'});
withLast = getframe(f);
assert_isfalse(isequal(withLast.cdata, withoutLabels.cdata));
%=============================================================================
