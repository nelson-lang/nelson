%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--INTERACTIVE TEST-->
% <--WEB GUI REQUIRED--> run with: nelson-webview --file runtests_web.m
%=============================================================================
% The web engine must identify itself and create figures offscreen.
assert_isequal(getnelsonmode(), 'GUI');
assert_isequal(getwebmode(), 'webview');
%=============================================================================
f = figure();
assert_istrue(isgraphics(f));
plot(1:10);
close(f);
%=============================================================================
f = uifigure('Visible', 'off');
d = uiprogressdlg(f, 'Title', 'Import', 'Message', 'Reading data', 'Value', 0.25);
assert_isequal(get(d, 'Title'), 'Import');
assert_isequal(get(d, 'Message'), 'Reading data');
assert_isequal(get(d, 'Value'), 0.25);
set(d, 'Value', 0.6);
set(d, 'Message', 'Writing data');
assert_isequal(get(d, 'Value'), 0.6);
assert_isequal(get(d, 'Message'), 'Writing data');
set(d, 'Indeterminate', 'on');
assert_istrue(get(d, 'Indeterminate') == 'on');
delete(d);
assert_isfalse(isvalid(d));
close(f);
%=============================================================================
