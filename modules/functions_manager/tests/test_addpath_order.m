%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Order of the folders, and folders already in the search path.
%=============================================================================
root = tempname();
folders = {[root, '/one'], [root, '/two'], [root, '/three']};
for k = 1:3
  mkdir(folders{k});
  filewrite([folders{k}, '/addpath_order_probe.m'], sprintf('function r = addpath_order_probe()\nr = %d;\nend\n', k));
end
[one, two, three] = deal(folders{:});
previous = path();
%=============================================================================
addpath(one, two, three);
[order, first, last] = probe_order(root);
asserts.isequal(order, {'one', 'two', 'three'});
asserts.istrue(first);
asserts.isequal(addpath_order_probe(), 1);
%=============================================================================
addpath(three);
asserts.isequal(probe_order(root), {'three', 'one', 'two'});
asserts.isequal(addpath_order_probe(), 3);
%=============================================================================
returned = addpath(three, '-end');
[order, first, last] = probe_order(root);
asserts.isequal(order, {'one', 'two', 'three'});
asserts.istrue(last);
asserts.isequal(addpath_order_probe(), 1);
asserts.istrue(contains(returned, 'three'));
%=============================================================================
addpath([two, pathsep(), one]);
asserts.isequal(probe_order(root), {'two', 'one', 'three'});
asserts.isequal(addpath_order_probe(), 2);
addpath(one, three, one);
asserts.isequal(probe_order(root), {'one', 'three', 'two'});
addpath(two, one, '-end');
asserts.isequal(probe_order(root), {'three', 'two', 'one'});
%=============================================================================
% same folder: nothing changes
current = path();
addpath([three, '/']);
asserts.isequal(path(), current);
%=============================================================================
rmpath(one);
rmpath(two);
rmpath(three);
asserts.isequal(path(), previous);
rmdir(root, 's');
%=============================================================================
function [order, first, last] = probe_order(root)
  [~, name] = fileparts(root);
  folders = strsplit(path(), pathsep());
  found = find(contains(folders, name));
  order = cell(1, numel(found));
  for k = 1:numel(found)
    [~, order{k}] = fileparts(folders{found(k)});
  end
  first = found(1) == 1 + ~isempty(userpath());
  last = found(end) == numel(folders);
end
%=============================================================================
