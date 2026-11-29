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
% The low level surface keeps the limits of the axes automatic: with its data given as
% properties it draws them, and without data it draws a default 3-by-3 surface.
%=============================================================================
f = figure('Visible', 'off');
ax = axes('Parent', f);
h = surface('Parent', ax, 'XData', [1 2; 1 2], 'YData', [1 1; 2 2], 'ZData', [0 1; 2 3], 'CData', ones(2));
asserts.isequal(ax.XLimMode, 'auto');
asserts.isequal(ax.YLimMode, 'auto');
asserts.isequal(ax.XLim, [1 2]);
asserts.isequal(ax.YLim, [1 2]);
asserts.isequal(h.ZData, [0 1; 2 3]);
close(f);
%=============================================================================
f = figure('Visible', 'off');
ax = axes('Parent', f);
h = surface();
asserts.isequal(h.ZData, eye(3));
asserts.isequal(ax.XLimMode, 'auto');
asserts.isequal(ax.XLim, [1 3]);
asserts.isequal(ax.YLim, [1 3]);
close(f);
