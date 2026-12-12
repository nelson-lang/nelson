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
% A callback can be a cell whose first element is a function name: the
% function receives the source, the event data and the other elements.
f = figure('Visible', 'off');
f.ButtonDownFcn = {'disp', 3};
assert_isequal(f.ButtonDownFcn, {'disp', 3});
% a column cell is accepted too, and an unknown name is only checked when called
f.ButtonDownFcn = {'callback_name_not_on_path'; 3};
assert_isequal(size(f.ButtonDownFcn), [2 1]);
% an empty cell clears the callback
f.ButtonDownFcn = {};
assert_isequal(f.ButtonDownFcn, '');
% the first element must be a function handle or a character vector
msg = [_('Got error for property: ButtonDownFcn'), newline, ...
  _(['Callback value must be a character vector, a function handle, or a cell array ', ...
  'containing character vector or function handle.'])];
assert_checkerror('f.ButtonDownFcn = {"disp", 3};', msg);
assert_checkerror('f.ButtonDownFcn = {3};', msg);
% a refused value leaves the callback as it was
f.ButtonDownFcn = @(src, evt) disp(1);
try
  f.ButtonDownFcn = {3};
catch
end
assert_isequal(class(f.ButtonDownFcn), 'function_handle');
close(f);
%=============================================================================
% the function named in the cell runs on a click
folder = fullfile(tempdir(), 'callback_cell_name');
mkdir(folder);
fid = fopen(fullfile(folder, 'record_callback_cell_name.m'), 'wt');
fprintf(fid, 'function record_callback_cell_name(src, evt, value)
');
fprintf(fid, '  global CALLBACK_CELL_NAME
');
fprintf(fid, '  CALLBACK_CELL_NAME = {class(src), value};
');
fprintf(fid, 'end
');
fclose(fid);
addpath(folder);
global CALLBACK_CELL_NAME
CALLBACK_CELL_NAME = {};
f = figure('Visible', 'off');
f.ButtonDownFcn = {'record_callback_cell_name', 7};
nelson.graphics.internal.figureMouseEvent(f, 'press', [10 10], 'web');
drawnow();
assert_isequal(CALLBACK_CELL_NAME{2}, 7);
close(f);
rmpath(folder);
rmdir(folder, 's');
clear global CALLBACK_CELL_NAME
%=============================================================================
