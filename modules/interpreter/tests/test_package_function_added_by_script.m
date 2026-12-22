%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% A script adds a package to the path, then calls it: a function named as the package also exists.
%=============================================================================
root = tempname();
mkdir([root, '/package/+late_package/+sub/+inner']);
mkdir([root, '/function']);
filewrite([root, '/package/+late_package/+sub/+inner/hello.m'], ...
  sprintf('function r = hello(varargin)\n  r = [''package '', int2str(nargin)];\nend\n'));
filewrite([root, '/function/late_package.m'], ...
  sprintf('function s = late_package()\n  s.sub.other = @(x) x + 1;\nend\n'));
filewrite([root, '/late_package_script.m'], sprintf(['addpath(''%s/package'');\n', ...
  'r1 = late_package.sub.inner.hello();\nr2 = late_package.sub.inner.hello(1, 2);\n', ...
  'r3 = late_package.sub.other(4);\n'], strrep(root, '\', '/')));
addpath([root, '/function']);
run([root, '/late_package_script.m']);
asserts.isequal(r1, 'package 0');
asserts.isequal(r2, 'package 2');
asserts.isequal(r3, 5);
%=============================================================================
rmpath([root, '/package']);
rmpath([root, '/function']);
rmdir(root, 's');
%=============================================================================
