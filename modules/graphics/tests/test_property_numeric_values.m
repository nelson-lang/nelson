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
% an on/off property given a number: nonzero is 'on'
f = figure('Visible', 'off');
l = plot(1:3);
set(l, 'Clipping', 0);
assert_isequal(char(l.Clipping), 'off');
set(l, 'Clipping', 2);
assert_isequal(char(l.Clipping), 'on');
set(l, 'Clipping', single(0));
assert_isequal(char(l.Clipping), 'off');
set(l, 'Clipping', NaN);
assert_isequal(char(l.Clipping), 'on');
set(l, 'Clipping', int8(0));
assert_isequal(char(l.Clipping), 'off');
l.Visible = 0;
assert_isequal(char(l.Visible), 'off');
l.Visible = 1;
assert_isequal(char(l.Visible), 'on');
%=============================================================================
% text and tick labels given numbers: one line per element, written as %g
t = text(0, 0, 'a');
t.String = pi;
assert_isequal(t.String, '3.14159');
t.String = 1234567;
assert_isequal(t.String, '1.23457e+06');
t.String = Inf;
assert_isequal(t.String, 'Inf');
t.String = [1.5 22 3];
assert_isequal(cellstr(t.String), {'1.5'; '22'; '3'});
ax = gca;
ax.XTickLabel = [1 2 3];
assert_isequal(cellstr(ax.XTickLabel), {'1'; '2'; '3'});
%=============================================================================
% text properties keep refusing numbers
refused = false;
try
  set(l, 'Tag', 5);
catch
  refused = true;
end
assert_istrue(refused);
close(f);
%=============================================================================
