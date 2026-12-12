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
% A table object as Data: numbered column and row headers take the variable
% and row names of the table, and keep following each new table until they
% are set; DisplayData is a table in display order.
%=============================================================================
f = uifigure('Visible', 'off', 'Position', [100 100 400 200]);
T = table([1; 2], {'a'; 'b'}, [true; false], 'VariableNames', {'N', 'S', 'L'});
t = uitable(f, 'Data', T, 'Position', [10 10 380 180]);
assert_isequal(t.ColumnName, {'N'; 'S'; 'L'});
assert_isequal(size(t.RowName), [0 0]);
assert_istrue(iscell(t.RowName));
assert_isequal(class(t.DisplayData), 'table');
%=============================================================================
% DisplayData follows DisplayColumnOrder
t.DisplayColumnOrder = [3 1 2];
D = t.DisplayData;
assert_isequal(class(D), 'table');
assert_isequal(D.Properties.VariableNames, {'L', 'N', 'S'});
assert_isequal(D.N, [1; 2]);
%=============================================================================
% a new table: the order is reset, the names follow it
t.Data = table([1; 2], [3; 4], 'RowNames', {'r1', 'r2'});
assert_isequal(t.DisplayColumnOrder, []);
assert_isequal(t.ColumnName, {'Var1'; 'Var2'});
assert_isequal(t.RowName, {'r1'; 'r2'});
% other Data keeps them
t.Data = magic(3);
assert_isequal(t.ColumnName, {'Var1'; 'Var2'});
assert_isequal(t.RowName, {'r1'; 'r2'});
%=============================================================================
% names set by the user stay
t2 = uitable(f, 'RowName', {'x'; 'y'}, 'ColumnName', {'A'});
t2.Data = table([1; 2]);
assert_isequal(t2.RowName, {'x'; 'y'});
assert_isequal(t2.ColumnName, {'A'});
t3 = uitable(f, 'Data', T);
t3.ColumnName = {'P'; 'Q'; 'R'};
t3.Data = table([1; 2]);
assert_isequal(t3.ColumnName, {'P'; 'Q'; 'R'});
assert_isequal(t3.RowName, {});
delete(f);
%=============================================================================
% the cells and headers of the table are drawn, without a row header
f = uifigure('Position', [100 100 400 200]);
t = uitable(f, 'Data', T, 'Position', [10 10 380 180]);
drawnow();
img = getframe(f).cdata;
dark = img(:, :, 1) < 100;
% header names, then the values of the first row
assert_istrue(nnz(dark(12:36, 12:30)) > 5);
assert_istrue(nnz(dark(38:58, 100:135)) > 0);
assert_istrue(nnz(dark(38:58, 137:160)) > 3);
% no row header: nothing written at the left of the first row
assert_isequal(nnz(dark(40:56, 13:40)), 0);
delete(f);
%=============================================================================
% an edit in the drawn table changes the variable, which keeps its class
f = uifigure('Visible', 'off');
t = uitable(f, 'Data', table(int8([1; 2]), [true; false], {'x'; 'y'}, ["s"; "t"]), ...
  'ColumnEditable', true);
nelson.graphics.internal.webUicontrolAction(t, 0, '{"row":1,"col":1,"value":"true"}');
nelson.graphics.internal.webUicontrolAction(t, 0, '{"row":0,"col":0,"value":"7"}');
nelson.graphics.internal.webUicontrolAction(t, 0, '{"row":0,"col":2,"value":"zz"}');
nelson.graphics.internal.webUicontrolAction(t, 0, '{"row":1,"col":3,"value":"w"}');
assert_isequal(t.Data.Var1, int8([7; 2]));
assert_isequal(t.Data.Var2, [true; true]);
assert_isequal(t.Data.Var3, {'zz'; 'y'});
assert_isequal(t.Data.Var4, ["s"; "w"]);
% a text is refused in a numeric variable
nelson.graphics.internal.webUicontrolAction(t, 0, '{"row":1,"col":0,"value":"abc"}');
assert_isequal(t.Data.Var1, int8([7; 2]));
delete(f);
%=============================================================================
