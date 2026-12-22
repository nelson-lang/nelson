%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% names that are not variables are accepted
names = {'foo/bar', 'foo bar', '1a', 'a.b', '+x', 'a-b', 'a)b', 'zz*'};
for k = 1:numel(names)
  clear(names{k});
end
%=============================================================================
% wildcards
ab1 = 1;
ab22 = 2;
cab = 3;
clear ab?
asserts.istrue(exist('ab1', 'var') == 0);
asserts.istrue(exist('ab22', 'var') == 1);
clear ab*
asserts.istrue(exist('ab22', 'var') == 0);
asserts.istrue(exist('cab', 'var') == 1);
%=============================================================================
% a rewritten package function is read again after clear
folder = tempname();
mkdir(folder);
mkdir([folder, '/+clearpathpkg']);
filename = [folder, '/+clearpathpkg/value.m'];
filewrite(filename, sprintf('function r = value()\n  r = 1;\nend\n'));
addpath(folder);
asserts.isequal(clearpathpkg.value(), 1);
filewrite(filename, sprintf('function r = value()\n  r = 2222;\nend\n'));
clear('+clearpathpkg/value');
asserts.isequal(clearpathpkg.value(), 2222);
% a package folder created after addpath is found after clear
mkdir([folder, '/+clearnewpkg']);
filewrite([folder, '/+clearnewpkg/value.m'], sprintf('function r = value()\n  r = 3;\nend\n'));
clear('+clearnewpkg/value');
asserts.isequal(clearnewpkg.value(), 3);
rmpath(folder);
rmdir(folder, 's');
%=============================================================================
