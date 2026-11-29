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
% Each colorbar call makes a new colorbar: it takes the place of the colorbar of the
% axes at the same location, and the colorbars at other locations stay.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f);
imagesc(ax, magic(4));
h1 = colorbar(ax, 'west');
drawnow();
h2 = colorbar(ax, 'west');
asserts.isfalse(isequal(h1, h2));
asserts.isfalse(isgraphics(h1));
asserts.isequal(numel(findobj(f, 'Type', 'colorbar')), 1);
h3 = colorbar(ax, 'south');
asserts.isequal(numel(findobj(f, 'Type', 'colorbar')), 2);
asserts.istrue(isgraphics(h2));
% without a location, the default one
h4 = colorbar(ax);
asserts.isequal(h4.Location, 'eastoutside');
asserts.isequal(numel(findobj(f, 'Type', 'colorbar')), 3);
h5 = colorbar(ax, 'Ticks', [2 4]);
asserts.isfalse(isgraphics(h4));
asserts.isequal(numel(findobj(f, 'Type', 'colorbar')), 3);
asserts.isequal(h5.Location, 'eastoutside');
close(f);
%=============================================================================
% two outside colorbars both take their room
f = figure('Visible', 'off', 'Position', [100 100 800 600]);
ax = axes('Parent', f);
surf(ax, peaks);
colorbar(ax, 'northoutside');
drawnow();
colorbar(ax, 'westoutside');
drawnow();
asserts.isequal(numel(findobj(f, 'Type', 'colorbar')), 2);
asserts.isapprox(ax.Position, [0.2228 0.09436 0.6923 0.6991], 1e-3);
close(f);
