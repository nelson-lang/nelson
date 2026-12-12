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
% closereq deletes the current figure, hidden handle or not
f = figure('Visible', 'off', 'HandleVisibility', 'off');
set(groot, 'CurrentFigure', f);
closereq();
assert_isfalse(isgraphics(f));
% called from a CloseRequestFcn, it deletes the figure being closed
f4 = figure('Visible', 'off');
f5 = figure('Visible', 'off');
figure(f4);
f5.CloseRequestFcn = @(src, evt) closereq();
close(f5);
assert_isfalse(isgraphics(f5));
assert_istrue(isgraphics(f4));
assert_isequal(f4.CloseRequestFcn, 'closereq');
close(f4);
assert_checkerror('closereq(1);', _('Too many input arguments.'));
%=============================================================================
