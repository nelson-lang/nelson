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
% an automatic Location reads the side where the tip is drawn, once it is drawn
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
p = plot(1:10, (1:10).^2);
dt1 = datatip(p, 5, 25);
dt2 = datatip(p, 10, 100);
dt3 = datatip(p, 1, 1);
drawnow();
assert_isequal(dt1.Location, 'northeast');
assert_isequal(dt2.Location, 'southwest');
assert_isequal(dt3.Location, 'northeast');
assert_isequal(dt2.LocationMode, 'auto');
%=============================================================================
% a Location given stays
dt2.Location = 'northeast';
drawnow();
assert_isequal(dt2.Location, 'northeast');
assert_isequal(dt2.LocationMode, 'manual');
close(f);
%=============================================================================
