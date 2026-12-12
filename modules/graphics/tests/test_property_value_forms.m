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
hold(ax, 'on');
%=============================================================================
% MaxRenderedResolution: 'none' or a whole number of pixels
im = image(ax, magic(3));
asserts.isequal(im.MaxRenderedResolution, 'none');
im.MaxRenderedResolution = 5;
asserts.isequal(im.MaxRenderedResolution, 5);
im.MaxRenderedResolution = 2.5;
asserts.isequal(im.MaxRenderedResolution, 2);
im.MaxRenderedResolution = 'none';
asserts.isequal(im.MaxRenderedResolution, 'none');
expectPropertyError(im, 'MaxRenderedResolution', 0);
expectPropertyError(im, 'MaxRenderedResolution', -1);
expectPropertyError(im, 'MaxRenderedResolution', [1 2]);
expectPropertyError(im, 'MaxRenderedResolution', 'abc', 'Nelson:graphics:invalidEnumeration');
%=============================================================================
% a chart made from arrays keeps a table variable as given: name, index, cell, string
s = scatter(ax, 1:3, 1:3);
s.SizeVariable = 'a';
asserts.isequal(s.SizeVariable, 'a');
s.ZVariable = "b";
asserts.isequal(s.ZVariable, "b");
s.SizeVariable = 3;
asserts.isequal(s.SizeVariable, 3);
s.SizeVariable = [1 2];
asserts.isequal(s.SizeVariable, [1 2]);
s.ColorVariable = {'a', 'b'};
asserts.isequal(s.ColorVariable, {'a', 'b'});
s.ColorVariable = ["a" "b"];
asserts.isequal(s.ColorVariable, ["a" "b"]);
s.ColorVariable = true;
asserts.isequal(s.ColorVariable, true);
s.ColorVariable = {};
asserts.isequal(s.ColorVariable, {});
s.ColorVariable = 'abc';
asserts.isequal(s.ColorVariable, 'abc');
% a value equal to the current one, as isequal tells, changes nothing
s.ColorVariable = [];
s.ColorVariable = '';
asserts.isequal(class(s.ColorVariable), 'double');
s.ColorVariable = zeros(1, 0);
s.ColorVariable = char(zeros(1, 0));
asserts.isequal(class(s.ColorVariable), 'double');
asserts.isequal(size(s.ColorVariable), [1 0]);
s.SizeVariable = 1;
s.SizeVariable = true;
asserts.isequal(class(s.SizeVariable), 'double');
s3 = scatter(ax, 1:3, 1:3);
s3.ColorVariable = '';
asserts.isequal(class(s3.ColorVariable), 'char');
asserts.isequal(size(s3.ColorVariable), [0 0]);
st = stem(ax, 1:3);
st.XVariable = 'x';
asserts.isequal(st.XVariable, 'x');
% but not for the data given: XDataMode or YDataMode is then 'manual'
expectPropertyError(s, 'XVariable', 'zzz', 'Nelson:graphics:variableWithManualData');
expectPropertyError(s, 'YVariable', 'zzz', 'Nelson:graphics:variableWithManualData');
expectPropertyError(st, 'YVariable', 'zzz', 'Nelson:graphics:variableWithManualData');
l = plot(ax, 1:3);
l.XVariable = 'x';
asserts.isequal(l.XVariable, 'x');
expectPropertyError(l, 'YVariable', 'zzz', 'Nelson:graphics:variableWithManualData');
%=============================================================================
% Title of a panel and Label of a constant line take numbers, as a text String does
p = uipanel(f);
p.Title = 5;
asserts.isequal(p.Title, '5');
p.Title = 3.25;
asserts.isequal(p.Title, '3.25');
p.Title = [1 2];
asserts.isequal(p.Title, ['1'; '2']);
p.Title = {'a', 'b'};
asserts.isequal(p.Title, {'a'; 'b'});
p.Title = [1 2; 3 4];
asserts.isequal(p.Title, '');
expectPropertyError(p, 'Title', true);
p.Title = 'panel';
asserts.isequal(p.Title, 'panel');
bg = uibuttongroup(f);
bg.Title = int8(3);
asserts.isequal(bg.Title, '3');
cl = xline(ax, 1);
cl.Label = 5;
asserts.isequal(cl.Label, '5');
cl.Label = [1 2];
asserts.isequal(cl.Label, ['1'; '2']);
%=============================================================================
% ColumnWidth of a table: 'auto', 'fit', '<n>x', or a cell row of these and of widths
ut = uitable(f, 'Data', magic(3));
asserts.isequal(ut.ColumnWidth, 'auto');
ut.ColumnWidth = 'fit';
asserts.isequal(ut.ColumnWidth, 'fit');
ut.ColumnWidth = '2x';
asserts.isequal(ut.ColumnWidth, '2x');
ut.ColumnWidth = 'AUTO';
asserts.isequal(ut.ColumnWidth, 'AUTO');
ut.ColumnWidth = {100, 'fit', '1x'};
asserts.isequal(ut.ColumnWidth, {100, 'fit', '1x'});
ut.ColumnWidth = {0};
asserts.isequal(ut.ColumnWidth, {0});
ut.ColumnWidth = string({'auto', 'fit'});
asserts.isequal(ut.ColumnWidth, {'auto', 'fit'});
ut.ColumnWidth = "auto";
asserts.isequal(ut.ColumnWidth, 'auto');
bad = {'1.5x', 'x', '5', 5, [100 200], {}, {-1}, {'abc'}, {100; 200}, '', [], {[]}, {'1.5x'}};
for k = 1:numel(bad)
  expectPropertyError(ut, 'ColumnWidth', bad{k});
end
asserts.isequal(ut.ColumnWidth, 'auto');
close(f);
%=============================================================================
function expectPropertyError(h, name, value, varargin)
  expected = 'Nelson:graphics:propertyError';
  if ~isempty(varargin)
    expected = varargin{1};
  end
  identifier = '';
  try
    set(h, name, value);
  catch e
    identifier = e.identifier;
  end
  asserts.isequal(identifier, expected);
end
%=============================================================================
