%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 2-->
%=============================================================================
% NFlow.modelica.toFmu: a cache entry left empty (an interrupted publish) is
% repaired by the next build, which publishes there again, so later calls reuse
% the cached FMU instead of rebuilding into a new private directory each time.
%=============================================================================
info = NFlow.modelica.info();
skip_testsuite(~info.capable, 'OpenModelica not available');
%=============================================================================
% a source of its own, so no other test shares the cache entry
src = sprintf('model EmptyEntry\n  output Real x(start = 1.0);\nequation\n  der(x) = -2 * x;\nend EmptyEntry;\n');
fmu = NFlow.modelica.toFmu(src);
entry = fileparts(fmu);
assert_istrue(contains(fmu, 'nflow_modelica_cache'));
%=============================================================================
% empty the entry, as an interrupted publish leaves it
rmdir(entry, 's');
mkdir(entry);
assert_istrue(isfolder(entry));
assert_isfalse(isfile(fmu));
fmu2 = NFlow.modelica.toFmu(src);
assert_isequal(fmu2, fmu);
assert_istrue(isfile(fmu));
fmu3 = NFlow.modelica.toFmu(src);
assert_isequal(fmu3, fmu);
%=============================================================================
