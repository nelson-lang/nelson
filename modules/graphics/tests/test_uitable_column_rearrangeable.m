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
% ColumnRearrangeable lets the user drag the column headers; the display order is
% kept in DisplayColumnOrder and DisplayData shows the columns in that order.
%=============================================================================
function test_uitable_column_rearrangeable()
  uf = uifigure('Visible', 'off');
  t = uitable(uf, 'Data', magic(3));
  assert_isequal(char(t.ColumnRearrangeable), 'off');
  assert_isequal(t.DisplayColumnOrder, []);
  % hidden: not listed by properties
  assert_isfalse(any(strcmp(properties(t), 'DisplayColumnOrder')));
  %---------------------------------------------------------------------------
  t.DisplayColumnOrder = [3 1 2];
  assert_isequal(t.DisplayColumnOrder, [3 1 2]);
  assert_isequal(t.DisplayData, [6 8 1; 7 3 5; 2 4 9]);
  assert_isequal(t.Data, magic(3));
  % the value is kept as given, even when it is not a permutation of the columns
  t.DisplayColumnOrder = [1 2];
  assert_isequal(t.DisplayColumnOrder, [1 2]);
  assert_isequal(t.DisplayData, magic(3));
  t.DisplayColumnOrder = [3; 1; 2];
  assert_isequal(size(t.DisplayColumnOrder), [3 1]);
  assert_isequal(t.DisplayData, [6 8 1; 7 3 5; 2 4 9]);
  % new column names keep the order
  t.ColumnName = {'X', 'Y', 'Z'};
  assert_isequal(t.DisplayColumnOrder, [3; 1; 2]);
  % new data shows its columns in their own order again
  t.Data = magic(4);
  assert_isequal(t.DisplayColumnOrder, []);
  assert_isequal(t.DisplayData, magic(4));
  t.Data = {1, 'a'; 2, 'b'};
  t.DisplayColumnOrder = [2 1];
  assert_isequal(t.DisplayData, {'a', 1; 'b', 2});
  t.DisplayColumnOrder = [];
  assert_isequal(t.DisplayData, {1, 'a'; 2, 'b'});
  %---------------------------------------------------------------------------
  % the page lists the columns in display order
  t.Data = magic(3);
  t.ColumnName = {'A', 'B', 'C'};
  t.ColumnEditable = [true false false];
  t.DisplayColumnOrder = [3 1 2];
  item = tableItem(uf);
  assert_isequal(item.data.columns, {'C'; 'A'; 'B'});
  assert_isequal(item.data.columnOrder, [2; 0; 1]);
  assert_isfalse(item.data.rearrangeable);
  assert_isequal(item.data.editable, [false; true; false]);
  assert_isequal(item.data.rows{1}, {'6'; '8'; '1'});
  %---------------------------------------------------------------------------
  % a drag is ignored while ColumnRearrangeable is 'off'
  nelson.graphics.internal.webUicontrolAction(t, 0, '{"rearrange":[0,2]}');
  assert_isequal(t.DisplayColumnOrder, [3 1 2]);
  t.ColumnRearrangeable = 'on';
  assert_istrue(tableItem(uf).data.rearrangeable);
  t.DisplayDataChangedFcn = @(src, evt) assignin('base', 'rearrange_event', evt);
  % column C, shown first, is dropped on the last position
  nelson.graphics.internal.webUicontrolAction(t, 0, '{"rearrange":[0,2]}');
  assert_isequal(t.DisplayColumnOrder, [1 2 3]);
  assert_isequal(t.DisplayData, magic(3));
  drawnow();
  evt = evalin('base', 'rearrange_event');
  assert_isequal(evt.Interaction, 'rearrange');
  assert_isequal(evt.InteractionColumn, 3);
  assert_isequal(evt.InteractionDisplayColumn, 3);
  assert_isequal(evt.DisplayColumnName, {'A', 'B', 'C'});
  assert_isequal(evt.EventName, 'DisplayDataChanged');
  nelson.graphics.internal.webUicontrolAction(t, 0, '{"rearrange":[2,0]}');
  assert_isequal(t.DisplayColumnOrder, [3 1 2]);
  %---------------------------------------------------------------------------
  % an edit names a display column: it lands in its Data column
  t.CellEditCallback = @(src, evt) assignin('base', 'rearrange_edit', evt);
  nelson.graphics.internal.webUicontrolAction(t, 0, '{"row":0,"col":1,"value":"42"}');
  assert_isequal(t.Data(1, 1), 42);
  assert_isequal(t.DisplayData(1, 2), 42);
  drawnow();
  evt = evalin('base', 'rearrange_edit');
  assert_isequal(evt.Indices, [1 1]);
  assert_isequal(evt.DisplayIndices, [1 2]);
  evalin('base', 'clear rearrange_event rearrange_edit');
  delete(uf);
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
