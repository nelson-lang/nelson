%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% DisplayRowOrder (hidden) lists the Data rows of DisplayData; a click on the
% header of a sortable column sorts the drawn rows, ascending then descending,
% and fires DisplayDataChangedFcn.
%=============================================================================
function test_uitable_column_sortable()
  uf = uifigure('Visible', 'off');
  t = uitable(uf, 'Data', magic(4));
  assert_isequal(t.DisplayRowOrder, []);
  assert_istrue(isprop(t, 'DisplayRowOrder'));
  assert_isfalse(any(strcmp(properties(t), 'DisplayRowOrder')));
  %---------------------------------------------------------------------------
  % the value is kept as given; DisplayData takes these rows
  t.DisplayRowOrder = [4 3 2 1];
  assert_isequal(t.DisplayData, magic(4)([4 3 2 1], :));
  t.DisplayColumnOrder = [2 1 3 4];
  assert_isequal(t.DisplayData, magic(4)([4 3 2 1], [2 1 3 4]));
  t.DisplayRowOrder = [2 1];
  assert_isequal(t.DisplayData, magic(4)([2 1], [2 1 3 4]));
  t.DisplayRowOrder = [1 1 2 3];
  assert_isequal(t.DisplayData, magic(4)([1 1 2 3], [2 1 3 4]));
  t.DisplayRowOrder = [4; 3; 2; 1];
  assert_isequal(size(t.DisplayRowOrder), [4 1]);
  % new column names keep it, new data resets it; new data as wide keeps the
  % column order, other data resets it
  t.ColumnName = {'a', 'b', 'c', 'd'};
  assert_isequal(t.DisplayRowOrder, [4; 3; 2; 1]);
  t.Data = magic(4) * 2;
  assert_isequal(t.DisplayRowOrder, []);
  assert_isequal(t.DisplayColumnOrder, [2 1 3 4]);
  assert_isequal(t.DisplayData, magic(4)(:, [2 1 3 4]) * 2);
  t.Data = [magic(4); 1 2 3 4];
  assert_isequal(t.DisplayColumnOrder, [2 1 3 4]);
  t.Data = magic(3);
  assert_isequal(t.DisplayColumnOrder, []);
  t.DisplayColumnOrder = [3 1 2];
  t.Data = {1 2 3; 4 5 6};
  assert_isequal(t.DisplayColumnOrder, [3 1 2]);
  t.DisplayColumnOrder = [];
  % rows of a cell array and of a table; row names stay in place
  t.Data = {3, 'x'; 1, 'y'};
  t.DisplayRowOrder = [2 1];
  assert_isequal(t.DisplayData, {1, 'y'; 3, 'x'});
  t.Data = table([3; 1; 2], {'c'; 'a'; 'b'});
  t.DisplayRowOrder = [2 3 1];
  D = t.DisplayData;
  assert_isequal(class(D), 'table');
  assert_isequal(D.Var1, [1; 2; 3]);
  assert_isequal(D.Var2, {'a'; 'b'; 'c'});
  t.Data = magic(3);
  t.RowName = {'r1'; 'r2'; 'r3'};
  t.DisplayRowOrder = [3 1 2];
  assert_isequal(t.RowName, {'r1'; 'r2'; 'r3'});
  % set from a script, the order leaves the drawn rows as they are
  item = tableItem(uf);
  assert_isequal(item.data.rows{1}, {'8'; '1'; '6'});
  %---------------------------------------------------------------------------
  % a click is ignored while the column is not sortable
  t.Data = [3 30; 1 10; NaN 5; 2 20];
  t.RowName = 'numbered';
  nelson.graphics.internal.webUicontrolAction(t, 0, '{"sort":0}');
  assert_isequal(t.DisplayRowOrder, []);
  t.ColumnSortable = [true false];
  nelson.graphics.internal.webUicontrolAction(t, 0, '{"sort":1}');
  assert_isequal(t.DisplayRowOrder, []);
  %---------------------------------------------------------------------------
  % ascending, missing values last, then descending
  t.DisplayDataChangedFcn = @(src, evt) assignin('base', 'sort_event', evt);
  nelson.graphics.internal.webUicontrolAction(t, 0, '{"sort":0}');
  assert_isequal(t.DisplayRowOrder, [2 4 1 3]);
  assert_isequal(t.DisplayData, t.Data([2 4 1 3], :));
  drawnow();
  evt = evalin('base', 'sort_event');
  assert_isequal(evt.Interaction, 'sort');
  assert_isequal(evt.InteractionColumn, 1);
  assert_isequal(evt.InteractionDisplayColumn, 1);
  assert_isequal(evt.DisplayRowName, {'2', '4', '1', '3'});
  item = tableItem(uf);
  assert_isequal(item.data.rows{1}, {'1'; '10'});
  assert_isequal(item.data.rowLabels, {'2'; '4'; '1'; '3'});
  assert_isequal(item.data.sortColumn, 0);
  assert_istrue(item.data.sortAscending);
  assert_isequal(item.data.sortable, [true; false]);
  nelson.graphics.internal.webUicontrolAction(t, 0, '{"sort":0}');
  assert_isequal(t.DisplayRowOrder, [1 4 2 3]);
  item = tableItem(uf);
  assert_isfalse(item.data.sortAscending);
  %---------------------------------------------------------------------------
  % an edit in the drawn table changes its own Data row
  t.ColumnEditable = true;
  nelson.graphics.internal.webUicontrolAction(t, 0, '{"row":0,"col":1,"value":"99"}');
  assert_isequal(t.Data(1, 2), 99);
  drawnow();
  evt = evalin('base', 'sort_event');
  assert_isequal(evt.Interaction, 'edit');
  assert_isequal(evt.InteractionColumn, 2);
  %---------------------------------------------------------------------------
  % texts sort after numbers in a cell array
  t.Data = {'b'; 2; 'a'; 1};
  t.ColumnSortable = true;
  nelson.graphics.internal.webUicontrolAction(t, 0, '{"sort":0}');
  assert_isequal(t.DisplayRowOrder, [4 2 3 1]);
  delete(uf);
  evalin('base', 'clear sort_event');
end
%=============================================================================
function item = tableItem(fig)
  s = jsondecode(nelson.graphics.internal.webDisplayList(fig));
  controls = s.controls;
  if ~iscell(controls)
    controls = num2cell(controls);
  end
  item = [];
  for k = 1:numel(controls)
    if strcmp(controls{k}.style, 'table')
      item = controls{k};
    end
  end
end
%=============================================================================
