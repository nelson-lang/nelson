%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
saved = nelson.os.internal.librarySearchPaths();
restore = onCleanup(@() nelson.os.internal.librarySearchPaths(saved));
nelson.os.internal.librarySearchPaths({});
asserts.istrue(isempty(nelson.os.internal.librarySearchPaths()));
directory = tempname();
mkdir(directory);
cleanup = onCleanup(@() rmdir(directory, 's'));
if ispc()
  before = nelson.os.internal.librarySearchPaths({directory, fullfile(directory, '.')});
  asserts.istrue(isempty(before));
  current = nelson.os.internal.librarySearchPaths();
  asserts.isequal(numel(current), 1);
  asserts.istrue(isfolder(current{1}));
  assert_rejected(@() nelson.os.internal.librarySearchPaths({directory, fullfile(directory, 'missing')}));
  asserts.isequal(nelson.os.internal.librarySearchPaths(), current);
  assert_rejected(@() nelson.os.internal.librarySearchPaths({'.'}));
  asserts.isequal(nelson.os.internal.librarySearchPaths(), current);
  assert_rejected(@() nelson.os.internal.librarySearchPaths(repmat({directory}, 1, 257)));
  asserts.isequal(nelson.os.internal.librarySearchPaths(), current);
  previous = nelson.os.internal.librarySearchPaths({});
  asserts.isequal(previous, current);
else
  assert_rejected(@() nelson.os.internal.librarySearchPaths({directory}));
end
asserts.istrue(isempty(nelson.os.internal.librarySearchPaths()));
clear cleanup;
clear restore;

function assert_rejected(callback)
  identifier = '';
  try
    callback();
  catch ex
    identifier = ex.identifier;
  end
  asserts.isequal(identifier, 'Nelson:nelsonc:nativeSearchPath');
end
