%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
moduleRoot = tempname();
mkdir(moduleRoot);
etcRoot = fullfile(moduleRoot, 'etc');
mkdir(etcRoot);
filewrite(fullfile(etcRoot, 'startup.m'), '');
filewrite(fullfile(etcRoot, 'finish.m'), '');
moduleName = ['nelson_test_module_', strrep(createGUID(), '-', '_')];
%=============================================================================
asserts.isfalse(ismodule(moduleName));
addmodule(moduleRoot, moduleName);
asserts.istrue(ismodule(moduleName));
asserts.isequal(modulepath(moduleName), moduleRoot);
asserts.isequal(modulepath(moduleName, 'root'), moduleRoot);
asserts.isequal(modulepath(moduleName, 'etc'), [moduleRoot, '/etc']);
asserts.isequal(modulepath(moduleName, 'functions'), [moduleRoot, '/functions']);
asserts.isequal(modulepath(moduleName, 'tests'), [moduleRoot, '/tests']);
% 'bin' must exist for an external module
binRoot = fullfile(moduleRoot, 'bin');
mkdir(binRoot);
asserts.isequal(modulepath(moduleName, 'bin'), [moduleRoot, '/bin']);
rmdir(binRoot);
asserts.istrue(startsWith(modulepath(moduleName, 'builtin'), [moduleRoot, '/builtin/libnls']));
%=============================================================================
removemodule(moduleName);
asserts.isfalse(ismodule(moduleName));
rmfile(fullfile(etcRoot, 'startup.m'));
rmfile(fullfile(etcRoot, 'finish.m'));
rmdir(etcRoot);
rmdir(moduleRoot);
%=============================================================================
