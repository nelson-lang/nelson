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
% Surfaces and implicit lines draw their markers.
f = figure('Visible', 'off');
ax = axes(f);
h = surf(ax, peaks(5));
drawnow();
asserts.isequal(numel(strfind(nelson.graphics.internal.webDisplayList(f), '"kind":"points"')), 0);
h.Marker = 'o';
drawnow();
asserts.isequal(numel(strfind(nelson.graphics.internal.webDisplayList(f), '"kind":"points"')), 1);
h.Marker = 'none';
drawnow();
asserts.isequal(numel(strfind(nelson.graphics.internal.webDisplayList(f), '"kind":"points"')), 0);
%=============================================================================
cla(ax);
h = fsurf(ax, @(x, y) x + y);
h.Marker = '+';
drawnow();
asserts.isequal(numel(strfind(nelson.graphics.internal.webDisplayList(f), '"kind":"points"')), 1);
%=============================================================================
cla(ax);
h = fimplicit(ax, @(x, y) x.^2 + y.^2 - 1);
drawnow();
asserts.isequal(numel(strfind(nelson.graphics.internal.webDisplayList(f), '"kind":"points"')), 0);
h.Marker = '+';
drawnow();
asserts.isequal(numel(strfind(nelson.graphics.internal.webDisplayList(f), '"kind":"points"')), 1);
delete(f);
%=============================================================================
