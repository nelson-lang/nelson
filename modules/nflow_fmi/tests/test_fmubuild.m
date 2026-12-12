%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ENGLISH IMPOSED-->
% <--SEQUENTIAL TEST REQUIRED-->
% <--C CPP COMPILER REQUIRED-->
%=============================================================================
% NFlow.fmi.build compiles the sources of an FMU for this platform: the bundled
% Dahlquist FMU without any binary is built again from sources/ and runs like
% the original.
%=============================================================================
skip_testsuite(~nelson.nflow.internal.fmiAvailable(), 'nflow_fmi runtime not available');
work = [tempname(), '_fmubuild'];
mkdir(work);
src = [modulepath('nflow_fmi', 'root'), '/examples/Dahlquist.fmu'];
% A source FMU: the original without its binaries/ folder.
tree = [work, '/tree'];
mkdir(tree);
unzip(src, tree);
rmdir([tree, '/binaries'], 's');
sourceFmu = [work, '/DahlquistSource.fmu'];
zip(sourceFmu, {[tree, '/modelDescription.xml'], [tree, '/sources'], [tree, '/documentation']}, [tree, '/']);
names = unzip(sourceFmu, [work, '/check0']);
assert_istrue(~any(contains(names, 'binaries')));
%=============================================================================
% Built to a new file, then in place.
built = NFlow.fmi.build(sourceFmu, [work, '/DahlquistBuilt.fmu']);
assert_isequal(built, [work, '/DahlquistBuilt.fmu']);
names = unzip(built, [work, '/check1']);
assert_istrue(any(endsWith(names, ['Dahlquist', getdynlibext()])));
p = NFlow.fmi.build(sourceFmu);
assert_isequal(p, sourceFmu);
names = unzip(sourceFmu, [work, '/check2']);
assert_istrue(any(endsWith(names, ['Dahlquist', getdynlibext()])));
%=============================================================================
% The built FMU runs like the original: x(1) of dx/dt = -x, x(0) = 1.
r1 = NFlow.fmi.coSimulate(src, 1, 0.1);
r2 = NFlow.fmi.coSimulate(built, 1, 0.1);
assert_istrue(max(abs(r1.outputs(:) - r2.outputs(:))) < 1e-12);
%=============================================================================
% 'OnlyIfMissing': an FMU that already holds a binary for this platform is kept.
[p, wasBuilt] = NFlow.fmi.build(src, [work, '/DahlquistKept.fmu'], 'OnlyIfMissing', true);
assert_isfalse(wasBuilt);
assert_istrue(isfile(p));
[p, wasBuilt] = NFlow.fmi.build(built, 'OnlyIfMissing', true);
assert_isfalse(wasBuilt);
assert_isequal(p, built);
src2 = [work, '/DahlquistSource2.fmu'];
zip(src2, {[tree, '/modelDescription.xml'], [tree, '/sources'], [tree, '/documentation']}, [tree, '/']);
[p, wasBuilt] = NFlow.fmi.build(src2, 'OnlyIfMissing', true);
assert_istrue(wasBuilt);
assert_isequal(p, src2);
%=============================================================================
% Errors.
try
  NFlow.fmi.build([work, '/missing.fmu']);
  error('NFlow.fmi.build:test', 'missing FMU accepted');
catch ex
  assert_isequal(ex.identifier, 'Nelson:nflow_fmi:fmuNotFound');
end
% Without binary nor source files: nothing to build.
bare = [work, '/DahlquistBare.fmu'];
zip(bare, {[tree, '/modelDescription.xml']}, [tree, '/']);
try
  NFlow.fmi.build(bare);
  error('NFlow.fmi.build:test', 'FMU without sources accepted');
catch ex
  assert_isequal(ex.identifier, 'Nelson:nflow_fmi:noSources');
end
%=============================================================================
rmdir(work, 's');
%=============================================================================
