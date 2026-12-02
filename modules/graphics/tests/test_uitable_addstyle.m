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
t = uitable(f, 'Data', magic(4));
sc = t.StyleConfigurations;
assert_isequal(class(sc), 'table');
assert_isequal(size(sc), [0 3]);
assert_isequal(sc.Properties.VariableNames, {'Target', 'TargetIndex', 'Style'});
%=============================================================================
% every target form, in the order given
addStyle(t, uistyle('BackgroundColor', [1 0.6 0]), 'cell', [2 3]);
addStyle(t, uistyle('FontColor', 'b', 'FontWeight', 'bold'), 'ROW', [4; 2]);
addStyle(t, uistyle('HorizontalAlignment', 'left'), "column", [1 2]);
addStyle(t, uistyle('BackgroundColor', [0.9 0.9 1]));
addStyle(t, uistyle('FontAngle', 'italic'), 'table', '');
addStyle(t, uistyle('BackgroundColor', 'g'), 'cell', [1 1; 2 2]);
addStyle(t, uistyle('BackgroundColor', 'y'), 'column', 'Beta');
addStyle(t, uistyle('BackgroundColor', 'y'), 'column', {'Alpha', 'Gamma'});
% indices beyond the data are kept, they style nothing
addStyle(t, uistyle('BackgroundColor', 'c'), 'row', 99);
sc = t.StyleConfigurations;
assert_isequal(height(sc), 9);
assert_isequal(class(sc.Target), 'categorical');
assert_isequal(cellstr(sc.Target)', {'cell', 'row', 'column', 'table', 'table', 'cell', 'column', 'column', 'row'});
assert_isequal(sc.TargetIndex{1}, [2 3]);
assert_isequal(sc.TargetIndex{2}, [4 2]);
assert_isequal(sc.TargetIndex{3}, [1 2]);
assert_isequal(sc.TargetIndex{4}, '');
assert_isequal(sc.TargetIndex{5}, '');
assert_isequal(sc.TargetIndex{6}, [1 1; 2 2]);
assert_isequal(sc.TargetIndex{7}, 'Beta');
assert_isequal(sc.TargetIndex{8}, {'Alpha', 'Gamma'});
assert_isequal(class(sc.Style), 'uistyle');
assert_isequal(sc.Style(1).BackgroundColor, [1 0.6 0]);
assert_isequal(sc.Style(2).FontWeight, 'bold');
assert_isequal(sc.Properties.RowNames', {'1', '2', '3', '4', '5', '6', '7', '8', '9'});
% the table keeps a copy of the style
s = uistyle('BackgroundColor', 'r');
addStyle(t, s, 'cell', [1 1]);
s.BackgroundColor = [0 1 0];
assert_isequal(t.StyleConfigurations.Style(10).BackgroundColor, [1 0 0]);
% changing Data keeps the styles
t.Data = magic(2);
assert_isequal(height(t.StyleConfigurations), 10);
%=============================================================================
removeStyle(t, 2);
sc = t.StyleConfigurations;
assert_isequal(height(sc), 9);
assert_isequal(cellstr(sc.Target(1:2))', {'cell', 'column'});
assert_isequal(sc.Properties.RowNames{end}, '9');
removeStyle(t, [1 2]);
assert_isequal(height(t.StyleConfigurations), 7);
removeStyle(t);
assert_isequal(size(t.StyleConfigurations), [0 3]);
% removing from an empty table is allowed
removeStyle(t);
%=============================================================================
% StyleConfigurations is read-only
try
  set(t, 'StyleConfigurations', t.StyleConfigurations);
  readOnly = false;
catch e
  readOnly = contains(e.message, 'Property is read-only: StyleConfigurations');
end
assert_istrue(readOnly);
%=============================================================================
msg = 'Wrong number of input arguments: 2 or 4 expected.';
assert_checkerror('addStyle(t, uistyle(), ''table'')', msg, 'Nelson:addStyle:wrongNumberOfInputs');
assert_checkerror('addStyle(t, uistyle(), ''row'')', msg, 'Nelson:addStyle:wrongNumberOfInputs');
assert_checkerror('addStyle(t, uistyle(), ''foo'', 1)', ...
  'Target must be ''cell'', ''row'', ''column'' or ''table''.', 'Nelson:addStyle:invalidTarget');
assert_checkerror('addStyle(t, uistyle(), ''cell'', [1 1 1])', ...
  'Cell target index must be an N-by-2 matrix of positive integers.', 'Nelson:addStyle:invalidCellIndex');
msg = 'Row target index must be a positive integer or a vector of positive integers.';
assert_checkerror('addStyle(t, uistyle(), ''row'', 0)', msg, 'Nelson:addStyle:invalidRowIndex');
assert_checkerror('addStyle(t, uistyle(), ''row'', logical([1 0 1]))', msg, 'Nelson:addStyle:invalidRowIndex');
msg = 'Column target index must be positive integers, a text, a string array or a cell array of texts.';
assert_checkerror('addStyle(t, uistyle(), ''column'', 1.5)', msg, 'Nelson:addStyle:invalidColumnIndex');
assert_checkerror('addStyle(t, uistyle(), ''column'', {1})', msg, 'Nelson:addStyle:invalidColumnIndex');
assert_checkerror('addStyle(t, uistyle(), ''table'', 1)', 'Table target index must be ''''.', ...
  'Nelson:addStyle:invalidTableIndex');
assert_checkerror('addStyle(t, 5)', 'A scalar uistyle object is expected.', 'Nelson:addStyle:uistyleExpected');
assert_checkerror('addStyle(t, [uistyle(), uistyle()])', 'A scalar uistyle object is expected.', ...
  'Nelson:addStyle:uistyleExpected');
assert_checkerror('addStyle(5, uistyle())', 'A uitable handle is expected.', 'Nelson:addStyle:uitableExpected');
assert_checkerror('addStyle(f, uistyle())', 'A uitable handle is expected.', 'Nelson:addStyle:uitableExpected');
addStyle(t, uistyle('FontWeight', 'bold'));
msg = 'Style order numbers must be positive integers.';
assert_checkerror('removeStyle(t, 0)', msg, 'Nelson:removeStyle:invalidOrderNumber');
assert_checkerror('removeStyle(t, [])', msg, 'Nelson:removeStyle:invalidOrderNumber');
assert_checkerror('removeStyle(t, 1.5)', msg, 'Nelson:removeStyle:invalidOrderNumber');
assert_checkerror('removeStyle(t, 2)', 'Style order number exceeds the number of styles.', ...
  'Nelson:removeStyle:orderNumberOutOfRange');
assert_checkerror('removeStyle(5)', 'A uitable handle is expected.', 'Nelson:removeStyle:uitableExpected');
delete(f);
%=============================================================================
% same behavior in a uifigure
uf = uifigure('Visible', 'off');
ut = uitable(uf, 'Data', magic(3));
addStyle(ut, uistyle('BackgroundColor', 'y'), 'row', 2);
assert_isequal(height(ut.StyleConfigurations), 1);
removeStyle(ut, 1);
assert_isequal(height(ut.StyleConfigurations), 0);
delete(uf);
%=============================================================================
