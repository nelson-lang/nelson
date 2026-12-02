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
t = uitable(f, 'Data', magic(3));
assert_isequal(t.RowName, 'numbered');
assert_isequal(t.ColumnName, 'numbered');
%=============================================================================
% names are stored as a cell column
t.RowName = {'a', 'b', 'c'};
assert_isequal(t.RowName, {'a'; 'b'; 'c'});
t.RowName = {'a'; 'b'; 'c'};
assert_isequal(t.RowName, {'a'; 'b'; 'c'});
t.ColumnName = {'x', 'y', 'z'};
assert_isequal(t.ColumnName, {'x'; 'y'; 'z'});
t.RowName = ["u", "v"];
assert_isequal(t.RowName, {'u'; 'v'});
t.RowName = {1, 2};
assert_isequal(t.RowName, {'1'; '2'});
t.RowName = {'', '', ''};
assert_isequal(t.RowName, {''; ''; ''});
%=============================================================================
% empty values hide the header
t.RowName = {};
assert_isequal(t.RowName, {});
t.RowName = cell(1, 0);
assert_isequal(size(t.RowName), [1 0]);
t.RowName = '';
assert_isequal(t.RowName, '');
t.RowName = [];
assert_isequal(t.RowName, '');
assert_isequal(class(t.RowName), 'char');
t.ColumnName = [];
assert_isequal(t.ColumnName, '');
%=============================================================================
t.RowName = "numbered";
assert_isequal(t.RowName, 'numbered');
t.RowName = 5;
assert_isequal(t.RowName, '5');
assert_error_contains(@() set(t, 'RowName', struct()), ...
  _('Expecting ''numbered'', a text, a cell array of texts or a string array.'));
%=============================================================================
% BackgroundColor: n-by-3 RGB triplets or color names
t.BackgroundColor = [1 1 1; 0.93 0.96 1];
assert_isequal(t.BackgroundColor, [1 1 1; 0.93 0.96 1]);
t.BackgroundColor = 'r';
assert_isequal(t.BackgroundColor, [1 0 0]);
t.BackgroundColor = {'white', 'blue'};
assert_isequal(t.BackgroundColor, [1 1 1; 0 0 1]);
msg = _('Expecting an n-by-3 array of RGB triplets or color names.');
assert_error_contains(@() set(t, 'BackgroundColor', [1 0]), msg);
assert_error_contains(@() set(t, 'BackgroundColor', [2 0 0]), msg);
%=============================================================================
delete(f);
%=============================================================================
function assert_error_contains(fn, expected)
  % the property name is reported before the message
  message = '';
  try
    fn();
  catch e
    message = e.message;
  end
  assert_istrue(contains(message, expected));
end
%=============================================================================
