%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 2-->
% <--SEQUENTIAL TEST REQUIRED-->
%=============================================================================
root = [tempdir(), 'test_savepath_', createGUID()];
mkdir(root);
previous_path = path();
previous_folder = pwd();
cleanup_root = onCleanup(@() rmdir(root, 's'));
cleanup_path = onCleanup(@() path(previous_path));
cleanup_folder = onCleanup(@() cd(previous_folder));
accent = char([233, 116, 233]);
names = {'plain', 'with space', 'it''s', accent, 'at the end'};
for k = 1:numel(names)
  mkdir([root, '/', names{k}]);
  addpath([root, '/', names{k}], '-end');
end
rmpath([root, '/plain']);
addpath([root, '/plain'], '-begin');
%=============================================================================
% the function file gives the path back, in the same order
asserts.isequal(nargin('savepath'), 1);
status = savepath([root, '/saved_path.m']);
asserts.isequal(status, 0);
asserts.isequal(class(status), 'double');
expected = path();
cd(root);
p = saved_path();
asserts.isequal(p, expected);
for k = 1:numel(names)
  rmpath([root, '/', names{k}]);
end
asserts.isfalse(contains(path(), 'with space'));
path(p);
asserts.isequal(path(), expected);
%=============================================================================
% the folders of the modules are not written
txt = fileread([root, '/saved_path.m']);
asserts.isfalse(contains(txt, [modulepath('core'), '/functions']));
asserts.istrue(contains(txt, 'it''''s'));
%=============================================================================
% relative name, string scalar, and a name that is not a valid function name
asserts.isequal(savepath('relative_path.m'), 0);
asserts.istrue(isfile([root, '/relative_path.m']));
asserts.isequal(savepath("string_path.m"), 0);
asserts.istrue(isfile([root, '/string_path.m']));
asserts.isequal(savepath('1-path.m'), 0);
asserts.istrue(startsWith(fileread([root, '/1-path.m']), 'function p = pathdef()'));
%=============================================================================
% file that cannot be written: status, or a warning without output
missing = [root, '/missing/saved_path.m'];
lastwarn('');
asserts.isequal(savepath(missing), 1);
asserts.isequal(lastwarn(), '');
asserts.isequal(savepath(root), 1);
savepath(missing);
[message_text, identifier] = lastwarn();
asserts.isequal(identifier, 'Nelson:savepath:cannotWriteFile');
asserts.istrue(contains(message_text, missing));
%=============================================================================
asserts.checkerror('savepath(1)', sprintf(_('Wrong type for argument #%d: %s expected.'), 1, 'string'));
asserts.checkerror('savepath('''')', _('The file name must not be empty.'));
asserts.checkerror('savepath(''a.m'', ''b.m'')', _('Too many input arguments.'));
%=============================================================================
