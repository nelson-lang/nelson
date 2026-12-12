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
% paper sizes and positions of the reference
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
assert_isequal(f.PaperUnits, 'centimeters');
assert_isequal(f.PaperType, 'A4');
assert_isapprox(f.PaperSize, [20.99999864 29.69999902], 1e-10);
assert_isapprox(f.PaperPosition, [3.091665987 9.29374951 14.81666667 11.1125], 1e-8);
f.PaperOrientation = 'landscape';
assert_isapprox(f.PaperSize, [29.69999902 20.99999864], 1e-10);
assert_isapprox(f.PaperPosition, [7.441666177 4.94374932 14.81666667 11.1125], 1e-8);
f.PaperOrientation = 'portrait';
f.PaperUnits = 'inches';
assert_isapprox(f.PaperSize, [8.267716 11.692913], 1e-12);
assert_isapprox(f.PaperPosition, [1.217191333 3.6589565 5.833333333 4.375], 1e-8);
f.PaperUnits = 'points';
assert_isapprox(f.PaperSize, [595.275552 841.889736], 1e-9);
assert_isapprox(f.PaperPosition, [87.637776 263.444868 420 315], 1e-8);
f.PaperUnits = 'normalized';
assert_isequal(f.PaperSize, [1 1]);
assert_isapprox(f.PaperPosition, [0.1472221994 0.3129208692 0.7055556012 0.3741582615], 1e-9);
f.PaperUnits = 'inches';
%=============================================================================
% the paper type sets the size, turned with the page
types = {'usletter', [8.5 11]; 'uslegal', [8.5 14]; 'tabloid', [11 17]; 'A0', [33.1354 46.8466]; ...
  'A3', [11.6944 16.5278]; 'A5', [5.8472 8.2639]; 'B4', [10.1258 14.3416]; 'C', [17 22]; ...
  'arch-B', [12 18]; 'arch-E', [36 48]};
for k = 1:size(types, 1)
  f.PaperType = types{k, 1};
  assert_isapprox(f.PaperSize, types{k, 2}, 1e-12);
end
f.PaperType = 'a4';
assert_isequal(f.PaperType, 'A4');
f.PaperOrientation = 'landscape';
f.PaperType = 'usletter';
assert_isequal(f.PaperSize, [11 8.5]);
assert_isapprox(f.PaperPosition, [2.583333333 2.0625 5.833333333 4.375], 1e-8);
%=============================================================================
% a size given by hand makes the type custom; a turn swaps its sides
f.PaperOrientation = 'portrait';
f.PaperSize = [12 10];
assert_isequal(f.PaperType, '<custom>');
assert_isequal(f.PaperOrientation, 'portrait');
f.PaperOrientation = 'landscape';
assert_isequal(f.PaperSize, [10 12]);
f.PaperOrientation = 'portrait';
f.PaperType = 'usletter';
%=============================================================================
% a manual position stays put; back to auto, the figure is centered again
f.PaperPosition = [1 1 5 4];
assert_isequal(f.PaperPositionMode, 'manual');
f.PaperOrientation = 'landscape';
assert_isequal(f.PaperPosition, [1 1 5 4]);
f.PaperOrientation = 'portrait';
f.PaperPositionMode = 'auto';
assert_isapprox(f.PaperPosition, [1.333333333 3.3125 5.833333333 4.375], 1e-8);
f.Position = [100 100 300 600];
assert_isapprox(f.PaperPosition, [2.6875 2.375 3.125 6.25], 1e-12);
f.PaperUnits = 'normalized';
f.PaperPosition = [0.1 0.1 0.5 0.5];
f.PaperUnits = 'inches';
assert_isapprox(f.PaperPosition, [0.85 1.1 4.25 5.5], 1e-12);
%=============================================================================
% an unknown value is refused
values = {'PaperType', 'foo', 'Nelson:graphics:invalidEnumeration'; ...
  'PaperOrientation', 'upside', 'Nelson:graphics:invalidEnumeration'; ...
  'PaperUnits', 'pixels', 'Nelson:graphics:propertyError'};
for k = 1:size(values, 1)
  identifier = '';
  try
    set(f, values{k, 1}, values{k, 2});
  catch err
    identifier = err.identifier;
  end
  assert_isequal(identifier, values{k, 3});
end
f.PaperOrientation = 'rotated';
assert_isequal(f.PaperSize, [11 8.5]);
close(f);
%=============================================================================
% a size given by hand names its standard type, in the orientation of the page
f = figure('Visible', 'off');
f.PaperUnits = 'centimeters';
f.PaperType = 'usletter';
f.PaperSize = [21 29.7];
assert_isequal(f.PaperType, 'A4');
f.PaperSize = [10 12];
assert_isequal(f.PaperType, '<custom>');
f.PaperSize = [29.7 21];
assert_isequal(f.PaperType, '<custom>');
f.PaperUnits = 'inches';
f.PaperSize = [8.5 11];
assert_isequal(f.PaperType, 'usletter');
f.PaperType = 'A';
f.PaperSize = [8.5 11];
assert_isequal(f.PaperType, 'A');
close(f);
%=============================================================================
