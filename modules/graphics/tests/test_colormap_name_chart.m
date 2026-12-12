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
% a colormap name gives the same map to a heatmap as to an axes
f = figure('Visible', 'off');
cleanup = onCleanup(@() close(f));
h = heatmap(f, magic(4));
colormap(h, 'gray');
asserts.isequal(h.Colormap, gray());
colormap(h, "hot");
asserts.isequal(h.Colormap, hot());
colormap('Jet');
asserts.isequal(h.Colormap, jet());
asserts.isequal(colormap(), jet());
colormap(h, 'default');
asserts.isequal(h.Colormap, parula());
%=============================================================================
ax = axes(figure('Visible', 'off'));
axesCleanup = onCleanup(@() close(ancestor(ax, 'figure')));
colormap(ax, 'gray');
asserts.isequal(ax.Colormap, gray());
%=============================================================================
