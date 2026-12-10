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
% ishghandle is true for valid graphics objects, like isgraphics.
f = figure('Visible', 'off');
ax = axes(f);
l = line(ax, 1:2, 1:2);
%=============================================================================
assert_istrue(ishghandle(f));
assert_istrue(ishghandle(groot));
assert_istrue(ishghandle(l, 'line'));
assert_isfalse(ishghandle(l, 'axes'));
assert_isequal(ishghandle([]), logical([]));
assert_isfalse(ishghandle('a'));
assert_isfalse(ishghandle({f}));
assert_isequal(ishghandle([f ax l]), [true true true]);
assert_isfalse(ishghandle(99));
delete(l);
assert_isfalse(ishghandle(l));
assert_checkerror('ishghandle()', _('Not enough input arguments.'));
close(f);
assert_isfalse(ishghandle(f));
%=============================================================================
