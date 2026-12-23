%=============================================================================

% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================

% This file is part of Nelson.
%=============================================================================

% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================

% the number of outputs of [c{1:n}] = ... is sent to static methods, methods and package functions
p = tempname();
mkdir(p);
mkdir([p, '/@dottedOutputs']);
mkdir([p, '/+dottedPackage']);
cleaner = onCleanup(@() cleanFolder(p));
classLines = { ...
  'classdef dottedOutputs'; ...
  '  methods (Static)'; ...
  '    function varargout = make(n)'; ...
  '      assert(nargout == n);'; ...
  '      varargout = num2cell(1:n);'; ...
  '    end'; ...
  '  end'; ...
  '  methods'; ...
  '    function varargout = get2(obj, n)'; ...
  '      assert(nargout == n);'; ...
  '      varargout = num2cell(1:n);'; ...
  '    end'; ...
  '  end'; ...
  'end'; ...
  };
filewrite([p, '/@dottedOutputs/dottedOutputs.m'], strjoin(classLines.', newline()));
functionLines = { ...
  'function varargout = make(n)'; ...
  '  assert(nargout == n);'; ...
  '  varargout = num2cell(1:n);'; ...
  'end'; ...
  };
filewrite([p, '/+dottedPackage/make.m'], strjoin(functionLines.', newline()));
addpath(p);
c = cell(1, 3);
[c{1:3}] = dottedOutputs.make(3);
asserts.isequal(c, {1, 2, 3});
[c{1:2}] = dottedPackage.make(2);
asserts.isequal(c, {1, 2, 3});
o = dottedOutputs();
d = cell(1, 2);
[d{1:2}] = o.get2(2);
asserts.isequal(d, {1, 2});
d = cell(1, 2);
[d{1:2}] = get2(o, 2);
asserts.isequal(d, {1, 2});
s.f = @(n) deal(n, n + 1);
[d{1:2}] = s.f(5);
asserts.isequal(d, {5, 6});
[c{:}] = dottedOutputs.make(3);
asserts.isequal(c, {1, 2, 3});
r = struct('x', {0, 0});
[r.x] = dottedOutputs.make(2);
asserts.isequal([r.x], [1 2]);
%=============================================================================
function cleanFolder(p)
  rmpath(p);
  rmdir(p, 's');
end
%=============================================================================

