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
% a file name without folder is written in the current folder
out = [tempdir(), 'saveas_bare_file_name'];
if ~isfolder(out)
  mkdir(out);
end
previous = cd(out);
cleanup = onCleanup(@() cd(previous));
f = figure('Visible', 'off', 'Position', [100 100 300 200]);
plot(1:10);
if isfile('bare_name.png')
  delete('bare_name.png');
end
saveas(f, 'bare_name.png');
assert_istrue(isfile(fullfile(out, 'bare_name.png')));
close(f);
%=============================================================================
% a missing folder is still refused
f = figure('Visible', 'off');
assert_checkerror('saveas(f, fullfile(out, ''no_such_folder'', ''a.png''))', ...
  sprintf('Parent directory does not exist: %s', strrep(fullfile(out, 'no_such_folder'), '\', '/')));
close(f);
%=============================================================================
