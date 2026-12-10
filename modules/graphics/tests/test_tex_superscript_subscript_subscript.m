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
% Non-regression tests for true super/subscript positioning of the TeX
% interpreter (raised / lowered runs at a smaller font), verified through the
% text Extent so no browser or reference image is required.
%=============================================================================
% A subscript is rendered at a smaller font and lowered: 'H_2O' is taller than
% 'H2O'. Its digit is narrower, but the marked-up text keeps a margin of a
% tenth of an em on each side, so it ends up a little wider (pixels, 20 points).
f = figure();
tfull = text(0.2, 0.5, 'H2O', 'Interpreter', 'tex', 'FontSize', 20, 'Units', 'pixels');
tsub = text(0.6, 0.5, 'H_2O', 'Interpreter', 'tex', 'FontSize', 20, 'Units', 'pixels');
drawnow();
asserts.isapprox(tfull.Extent(3:4), [55 30], 0, 0.05);
asserts.isapprox(tsub.Extent(3), 56.41, 0, 0.05);
asserts.istrue(tsub.Extent(4) > tfull.Extent(4));
close(f);
%=============================================================================
