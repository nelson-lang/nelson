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
% A logical value of a uitable is drawn as a check box: a click in an editable
% column gives the other value. Only the data columns are drawn: names past them
% are left out, and a data column past the names has an empty header and shows
% its numbers on the left.
%=============================================================================
function test_uitable_logical_checkbox()
  uf = uifigure('Visible', 'off', 'Position', [100 100 360 200]);
  t = uitable(uf, 'Position', [20 20 320 160], 'Data', {1, true, 'a'; 2, false, 'b'}, ...
    'ColumnEditable', [false true false]);
  item = tableItem(uf);
  assert_isequal(item.data.checks, [-1 1 -1; -1 0 -1]);
  % the text of a logical cell is kept for the other renderers
  assert_isequal(item.data.rows{1}, {'1'; 'true'; 'a'});
  %---------------------------------------------------------------------------
  % a click in the editable column toggles the value and fires CellEditCallback
  t.CellEditCallback = @(src, evt) assignin('base', 'checkbox_event', evt);
  nelson.graphics.internal.webUicontrolAction(t, 0, '{"row":1,"col":1,"value":"true"}');
  assert_isequal(t.Data{2, 2}, true);
  assert_isequal(class(t.Data{2, 2}), 'logical');
  drawnow();
  evt = evalin('base', 'checkbox_event');
  assert_isequal(evt.Indices, [2 2]);
  assert_isequal(evt.NewData, true);
  item = tableItem(uf);
  assert_isequal(item.data.checks(2, :), [-1 1 -1]);
  %---------------------------------------------------------------------------
  % a logical matrix
  t.Data = logical([1 0; 0 1]);
  t.ColumnEditable = true;
  item = tableItem(uf);
  assert_isequal(item.data.checks, [1 0; 0 1]);
  nelson.graphics.internal.webUicontrolAction(t, 0, '{"row":0,"col":0,"value":"false"}');
  assert_isequal(t.Data, logical([0 0; 0 1]));
  %---------------------------------------------------------------------------
  % a logical variable of a table
  t.Data = table([1; 2], [true; false], {'x'; 'y'});
  item = tableItem(uf);
  assert_isequal(item.data.checks, [-1 1 -1; -1 0 -1]);
  %---------------------------------------------------------------------------
  % no logical value: no check box state is sent
  t.Data = magic(2);
  item = tableItem(uf);
  assert_isfalse(isfield(item.data, 'checks'));
  %---------------------------------------------------------------------------
  % names past the data are not drawn
  t.ColumnName = {'a', 'b', 'c'};
  item = tableItem(uf);
  assert_isequal(item.data.columns, {'a'; 'b'});
  assert_isequal(t.ColumnName, {'a'; 'b'; 'c'});
  % a data column past the names has an empty header
  t.Data = [1 2 3; 4 5 6];
  t.ColumnName = {'a', 'b'};
  item = tableItem(uf);
  assert_isequal(item.data.columns, {'a'; 'b'; ''});
  % without data, the names are drawn
  t.Data = [];
  t.ColumnName = {'a', 'b'};
  item = tableItem(uf);
  assert_isequal(item.data.columns, {'a'; 'b'});
  delete(uf);
  evalin('base', 'clear checkbox_event');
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
