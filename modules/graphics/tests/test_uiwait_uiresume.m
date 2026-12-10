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
% WaitStatus: hidden, empty until uiwait or a value given
assert_isequal(get(f, 'WaitStatus'), []);
assert_isfalse(any(strcmp(fieldnames(get(f)), 'WaitStatus')));
%=============================================================================
% uiresume ends the wait
t = timer('StartDelay', 0.2, 'TimerFcn', @(~, ~) record_and_resume(f));
start(t);
tic();
uiwait(f);
elapsed = toc();
delete(t);
assert_istrue(elapsed < 3);
assert_isequal(getappdata(f, 'inside'), 'waiting');
assert_isequal(get(f, 'WaitStatus'), 'inactive');
%=============================================================================
% the timeout ends the wait
tic();
uiwait(f, 1);
elapsed = toc();
assert_istrue(elapsed >= 0.9 && elapsed < 3);
assert_isequal(get(f, 'WaitStatus'), 'inactive');
%=============================================================================
% a timeout below one second is one second
lastwarn('');
tic();
uiwait(f, 0.1);
elapsed = toc();
assert_istrue(elapsed >= 0.9);
[msg, id] = lastwarn();
assert_isequal(id, 'Nelson:uiwait:timeoutTooShort');
assert_isequal(msg, _('Timeout below one second: one second is used.'));
%=============================================================================
% setting WaitStatus to 'inactive' ends the wait too
t = timer('StartDelay', 0.2, 'TimerFcn', @(~, ~) set(f, 'WaitStatus', 'inactive'));
start(t);
tic();
uiwait(f, 10);
elapsed = toc();
delete(t);
assert_istrue(elapsed < 5);
%=============================================================================
% the current figure by default
set(0, 'CurrentFigure', f);
t = timer('StartDelay', 0.2, 'TimerFcn', @(~, ~) uiresume());
start(t);
tic();
uiwait();
elapsed = toc();
delete(t);
assert_istrue(elapsed < 5);
%=============================================================================
% values: a word of the list, case and prefix free
set(f, 'WaitStatus', 'wait');
assert_isequal(get(f, 'WaitStatus'), 'waiting');
set(f, 'WaitStatus', 'Inactive');
assert_isequal(get(f, 'WaitStatus'), 'inactive');
msg = [_('Got error for property: WaitStatus'), newline, _('Illegal selection for property.')];
assert_checkerror('set(f, ''WaitStatus'', ''foo'')', msg);
uiresume(f);
assert_isequal(get(f, 'WaitStatus'), 'inactive');
%=============================================================================
ax = axes(f);
assert_checkerror('uiwait(42)', _('Figure object expected.'));
assert_checkerror('uiwait(ax)', _('Figure object expected.'));
assert_checkerror('uiwait(f, ''a'')', _('Timeout must be a numeric value.'));
assert_checkerror('uiresume(ax)', _('Figure object expected.'));
%=============================================================================
% deleting the figure ends the wait
t = timer('StartDelay', 0.2, 'TimerFcn', @(~, ~) delete(f));
start(t);
tic();
uiwait(f);
elapsed = toc();
delete(t);
assert_istrue(elapsed < 5);
assert_isfalse(isgraphics(f));
%=============================================================================
function record_and_resume(f)
  setappdata(f, 'inside', get(f, 'WaitStatus'));
  uiresume(f);
end
%=============================================================================
