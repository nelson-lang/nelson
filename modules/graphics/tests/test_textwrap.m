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
s = 'The quick brown fox jumps over the lazy dog near the river bank';
% columns: a line ends after its last space
out = textwrap({s}, 20);
asserts.isequal(out, {'The quick brown fox '; 'jumps over the lazy '; 'dog near the river '; 'bank'});
out = textwrap({'abcdefghijklmnopqrstuvwxyz0123456789'}, 10);
asserts.isequal(out, {'abcdefghij'; 'klmnopqrst'; 'uvwxyz0123'; '456789'});
out = textwrap({sprintf('line one\nline two')}, 30);
asserts.isequal(out, {'line one'; 'line two'});
out = textwrap({'a  b   c'}, 3);
asserts.isequal(out, {'a  '; 'b  '; 'c'});
out = textwrap({'short', 'a second one'}, 8);
asserts.isequal(out, {'short'; 'a '; 'second '; 'one'});
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
u = uicontrol(f, 'Style', 'text', 'Position', [10 10 100 40]);
out = textwrap(u, {s}, 12);
asserts.isequal(out, {'The quick '; 'brown fox '; 'jumps over '; 'the lazy '; 'dog near '; 'the river '; 'bank'});
% the width of the control: no line wider than it, no trailing space
[out, pos] = textwrap(u, {s});
asserts.istrue(numel(out) >= 3);
asserts.isequal(strjoin(out', ' '), s);
asserts.isequal(cellfun(@deblank, out, 'UniformOutput', false), out);
probe = uicontrol(f, 'Style', 'text', 'Visible', 'off');
for k = 1:numel(out)
  probe.String = out{k};
  asserts.istrue(probe.Extent(3) <= 100 - 4 / 3 || ~any(out{k} == ' '));
end
asserts.isapprox(pos(1:3), [10 10 100 - 4 / 3], 1e-10);
asserts.istrue(pos(4) > 0);
wide = textwrap(uicontrol(f, 'Style', 'text', 'Position', [10 10 400 40]), {s});
asserts.istrue(numel(wide) < numel(out));
% the position comes in the units of the control
u.Units = 'normalized';
[~, posn] = textwrap(u, {s});
asserts.isapprox(posn(1:3), [9 / 560, 9 / 420, (100 - 4 / 3) / 560], 1e-4);
asserts.isequal(u.Units, 'normalized');
close(f);
%=============================================================================
msg = 'First input argument must be a uicontrol or a cell array.';
assert_checkerror('textwrap(3, 4)', msg, 'Nelson:textwrap:invalidFirstInput');
msg = 'The number of columns must be a positive integer.';
assert_checkerror('textwrap({''a''}, 0)', msg, 'Nelson:textwrap:invalidColumns');
%=============================================================================
