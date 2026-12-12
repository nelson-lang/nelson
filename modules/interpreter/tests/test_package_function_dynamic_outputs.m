%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
directory = tempname();
mkdir(fullfile(directory, '+nd_dyn_pkg'));
cleanup = onCleanup(@() rmdir(directory, 's'));
previousPath = path();
restore = onCleanup(@() path(previousPath));
filewrite(fullfile(directory, '+nd_dyn_pkg', 'two.m'), {'function [a, b] = two(x)', 'a = x;', 'b = 2 * x;', 'end'});
filewrite(fullfile(directory, 'nd_dyn_wrap.m'), {'function varargout = nd_dyn_wrap(x)', ...
  '[varargout{1:max(1, nargout)}] = nd_dyn_pkg.two(x);', 'end'});
addpath(directory);
%=============================================================================
% A comma-list target asks a package function for as many outputs as it holds.
[p, q] = nd_dyn_wrap(3);
asserts.isequal([p, q], [3, 6]);
asserts.isequal(nd_dyn_wrap(4), 4);
eval('c = cell(1, 2); [c{:}] = nd_dyn_pkg.two(5);');
asserts.isequal(c, {5, 10});
eval('d = cell(1, 3); [d{1:2}] = nd_dyn_pkg.two(1);');
asserts.isequal(d, {1, 2, []});
s = struct('f', {0, 0});
eval('[s.f] = nd_dyn_pkg.two(7);');
asserts.isequal([s.f], [7, 14]);
%=============================================================================
% A dotted builtin with two outputs.
eval('e = cell(1, 2); [e{:}] = asserts.istrue(true);');
asserts.isequal(e, {true, ''});
%=============================================================================
