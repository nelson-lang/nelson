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
% An empty subset of a handle array, or a handle array emptied by deletion,
% keeps the class of its elements.
%=============================================================================
WORK = [tempdir(), 'handle_empty_subset_', createGUID()];
mkdir(WORK);
fid = fopen([WORK, '/EmptySubsetHandle.m'], 'w');
fprintf(fid, '%s\n', 'classdef EmptySubsetHandle < handle', '  properties', '    p = 1;', ...
  '  end', 'end');
fclose(fid);
addpath(WORK);
%=============================================================================
h = [EmptySubsetHandle, EmptySubsetHandle];
%=============================================================================
R = h([]);
asserts.isequal(class(R), 'EmptySubsetHandle');
asserts.isequal(size(R), [0 0]);
asserts.istrue(isa(R, 'handle'));
asserts.isequal(class(h(1, [])), 'EmptySubsetHandle');
asserts.isequal(size(h(1, [])), [1 0]);
asserts.isequal(class(h([], 1)), 'EmptySubsetHandle');
asserts.isequal(size(h([], 1)), [0 1]);
asserts.isequal(class(h(false(1, 2))), 'EmptySubsetHandle');
asserts.isequal(size(h(false(1, 2))), [1 0]);
asserts.isequal(class(h(1:0)), 'EmptySubsetHandle');
asserts.isequal(size(h(1:0)), [1 0]);
asserts.isequal(class(h([], :)), 'EmptySubsetHandle');
asserts.isequal(size(h([], :)), [0 2]);
asserts.isequal(class(h(:, [])), 'EmptySubsetHandle');
%=============================================================================
s = h(1);
asserts.isequal(class(s([])), 'EmptySubsetHandle');
e = EmptySubsetHandle.empty();
asserts.isequal(class(e([])), 'EmptySubsetHandle');
%=============================================================================
g = h;
g(:) = [];
asserts.isequal(class(g), 'EmptySubsetHandle');
asserts.isequal(size(g), [0 0]);
g = h;
g([1 2]) = [];
asserts.isequal(class(g), 'EmptySubsetHandle');
asserts.isequal(size(g), [1 0]);
g = h;
g(:, [1 2]) = [];
asserts.isequal(class(g), 'EmptySubsetHandle');
asserts.isequal(size(g), [1 0]);
g = h;
g(1) = [];
asserts.isequal(class(g), 'EmptySubsetHandle');
asserts.isequal(size(g), [1 1]);
%=============================================================================
C = {h([])};
asserts.isequal(class(C{1}), 'EmptySubsetHandle');
R = [h([]), h([])];
asserts.isequal(class(R), 'EmptySubsetHandle');
R = [h([]), h(1)];
asserts.isequal(class(R), 'EmptySubsetHandle');
asserts.isequal(size(R), [1 1]);
z = h([]);
z(2) = EmptySubsetHandle;
asserts.isequal(class(z), 'EmptySubsetHandle');
asserts.isequal(size(z), [1 2]);
%=============================================================================
rmpath(WORK);
clear h s e g z R C EmptySubsetHandle
rmdir(WORK, 's');
%=============================================================================
