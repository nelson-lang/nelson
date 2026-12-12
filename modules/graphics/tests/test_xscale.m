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
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, 1:10);
assert_isequal(xscale(), 'linear');
assert_isequal(xscale(ax), 'linear');
xscale('log');
assert_isequal(ax.XScale, 'log');
xscale(ax, "linear");
assert_isequal(ax.XScale, 'linear');
yscale log
assert_isequal(ax.YScale, 'log');
zscale(ax, 'LOG');
assert_isequal(ax.ZScale, 'log');
assert_isequal(yscale(ax), 'log');
%=============================================================================
assert_checkerror('s = xscale(''log'');', _('Too many output arguments.'), 'Nelson:nargoutchk:tooManyOutputs');
assert_checkerror('xscale(ax, ''log'', 1);', _('Too many input arguments.'));
assert_checkerror('xscale(''cubic'');', _('Scale must be ''linear'' or ''log''.'), 'Nelson:rulerScale:invalidScale');
assert_checkerror('xscale(f, ''log'');', _('First argument must be an axes.'), 'Nelson:rulerScale:invalidAxes');
pax = polaraxes(figure('Visible', 'off'));
assert_checkerror('xscale(pax);', _('xscale is not supported for polar axes.'), 'Nelson:rulerScale:polarAxes');
close all
%=============================================================================
