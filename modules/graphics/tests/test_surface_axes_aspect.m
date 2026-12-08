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
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
Z = peaks(50);
surface(Z);
drawnow();
ax = gca();
asserts.isapprox(ax.ZLim, [min(Z(:)) max(Z(:))], 1e-12);
asserts.isapprox(ax.DataAspectRatio, [3.43183191289405 3.43183191289405 1], 1e-12);
asserts.isapprox(ax.PlotBoxAspectRatio, [1 343/434 343/434], 1e-7);
close(f);
%=============================================================================
