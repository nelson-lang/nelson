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
% paper positions of the reference, in inches
f = figure('Visible', 'off', 'PaperUnits', 'inches', 'PaperType', 'usletter');
assert_isequal(orient(f), 'portrait');
orient(f, 'landscape');
assert_isequal(f.PaperOrientation, 'landscape');
assert_isequal(f.PaperSize, [11 8.5]);
assert_isequal(f.PaperPositionMode, 'auto');
assert_isequal(orient(f), 'landscape');
orient(f, 'portrait');
assert_isequal(f.PaperSize, [8.5 11]);
orient(f, 'tall');
assert_isequal(orient(f), 'tall');
assert_isequal(f.PaperPositionMode, 'manual');
assert_isapprox(f.PaperPosition, [0.25 0.25 8 10.5], 1e-12);
orient(f, 'landscape');
assert_isapprox(f.PaperPosition, [0.25 0.25 10.5 8], 1e-12);
orient(f, 'portrait');
assert_isapprox(f.PaperPosition, [0.25 2.5 8 6], 1e-12);
assert_isequal(orient(f), 'portrait');
assert_isequal(f.PaperUnits, 'inches');
% the units of the figure are kept
f2 = figure('Visible', 'off', 'PaperUnits', 'centimeters', 'PaperType', 'A4');
orient(f2, 'tall');
assert_isequal(f2.PaperUnits, 'centimeters');
assert_isapprox(f2.PaperPosition, [0.635 0.635 19.72999864 28.42999902], 1e-8);
orient(f2, "Landscape");
assert_isequal(f2.PaperOrientation, 'landscape');
orient('portrait');
assert_isequal(get(gcf, 'PaperOrientation'), 'portrait');
%=============================================================================
assert_checkerror('orient(f, ''foo'');', _('Orientation must be ''portrait'', ''landscape'' or ''tall''.'), ...
  'Nelson:orient:invalidOrientation');
assert_checkerror('orient(1:2, ''tall'');', _('First argument must be a figure.'), 'Nelson:orient:invalidFigure');
close all
%=============================================================================
