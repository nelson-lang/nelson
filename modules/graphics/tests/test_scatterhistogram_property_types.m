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
% types and defaults of the scatterhistogram properties
f = figure('Visible', 'off');
s = scatterhistogram(1:10, (1:10) .^ 2);
assert_isequal(s.FontName, 'Helvetica');
assert_isequal(s.XVariable, '');
assert_isequal(s.YVariable, '');
assert_isequal(s.GroupVariable, '');
assert_isequal(class(s.LegendVisible), 'char');
assert_isequal(s.LegendVisible, 'off');
assert_isequal(s.MarkerFilled, 'on');
assert_isequal(s.MarkerStyle, "o");
assert_isequal(s.LineStyle, "-");
assert_isequal(size(s.BinWidths), [2 1]);
% a scalar width is given to both histograms, a row is refused
s.BinWidths = 2;
assert_isequal(s.BinWidths, [2; 2]);
msg = 'BinWidths expected as a positive scalar, a 2-by-1 vector or a 2-by-n matrix.';
refused = false;
try
  s.BinWidths = [3 4];
catch e
  refused = contains(e.message, msg);
end
assert_istrue(refused);
cmd = 'scatterhistogram(1:10, 1:10, ''BinWidths'', [1 2]);';
assert_checkerror(cmd, msg, 'Nelson:scatterhistogram:invalidBinWidthsShape');
s.MarkerFilled = 'off';
assert_isequal(s.MarkerFilled, 'off');
s.LineStyle = '--';
assert_isequal(s.LineStyle, "--");
close(f);
%=============================================================================
% groups: one style and one column of widths per group, legend shown
f = figure('Visible', 'off');
tbl = table([1; 2; 3; 4; 5; 6], [2; 4; 1; 5; 3; 6], categorical({'a'; 'b'; 'a'; 'b'; 'a'; 'b'}), ...
  'VariableNames', {'X', 'Y', 'G'});
s = scatterhistogram(tbl, 'X', 'Y', 'GroupVariable', 'G', 'MarkerStyle', {'o', 'x'}, ...
  'LineStyle', {'-', ':'}, 'BinWidths', [1; 2]);
assert_isequal(s.XVariable, 'X');
assert_isequal(s.GroupVariable, 'G');
assert_isequal(s.MarkerStyle, ["o", "x"]);
assert_isequal(s.LineStyle, ["-", ":"]);
assert_isequal(s.BinWidths, [1 1; 2 2]);
assert_isequal(s.LegendVisible, 'on');
assert_istrue(isgraphics(findobj(f, 'Type', 'legend')));
s2 = scatterhistogram(figure('Visible', 'off'), tbl, 'X', 'Y', 'GroupVariable', 'G');
assert_isequal(size(s2.BinWidths), [2 2]);
s3 = scatterhistogram(figure('Visible', 'off'), tbl, 'X', 'Y', 'GroupVariable', 'G', 'LegendVisible', 'off');
assert_isequal(s3.LegendVisible, 'off');
close('all');
%=============================================================================
