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
%=============================================================================
% Reading then writing a file in its own SSP version keeps its content: the
% written XML is structurally identical to the original (comments, prefixes
% and attribute order aside), external .ssv/.ssm files included, and stays
% valid.
%=============================================================================
C = [modulepath('nflow_ssp'), '/tests/corpus/'];
files = {'ecos/dp_ship/SystemStructure.ssd', 'ecos/quarter_truck/SystemStructure.ssd', ...
  'libcosim/demo/SystemStructure.ssd', 'libcosim/demo/no_algorithm_element/SystemStructure.ssd', ...
  'libcosim/demo/proxy/SystemStructure.ssd', 'libcosim/linear_transformation/SystemStructure.ssd', ...
  'pyssp_standard/embrace/SystemStructure.ssd', 'ssp4sim/embrace_scen/SystemStructure.ssd', ...
  'ssp4sim/references/SystemStructure.ssd', 'ssp4sim/references/SystemStructure_short.ssd'};
for k = 1:numel(files)
  src = [C, files{k}];
  s = NFlow.ssp.read(src);
  W = tempname();
  mkdir(W);
  out = fullfile(W, 'SystemStructure.ssd');
  NFlow.ssp.write(out, s, 'Validate', false);
  d = nelson.nflow.internal.sspTreeDiff(src, out);
  assert_isequal(d, '', files{k});
  rmdir(W, 's');
end
%=============================================================================
% External .ssv and .ssm files are rewritten unchanged.
src = [C, 'pyssp_standard/embrace/SystemStructure.ssd'];
W = tempname();
mkdir(W);
out = fullfile(W, 'SystemStructure.ssd');
NFlow.ssp.write(out, NFlow.ssp.read(src), 'Validate', false);
for rel = {'resources/ECS_HW.ssm', 'resources/RAPID_Systems_2021-03-29_Test_1.ssv'}
  a = fullfile(fileparts(src), rel{1});
  b = fullfile(W, rel{1});
  assert_istrue(isfile(b));
  assert_isequal(nelson.nflow.internal.sspTreeDiff(a, b), '', rel{1});
end
rmdir(W, 's');
%=============================================================================
% A package keeps its resources (the FMUs) and stays valid.
src = [C, 'fmu_manipulation_toolbox/bouncing.ssp'];
s = NFlow.ssp.read(src);
out = [tempname(), '.ssp'];
diags = NFlow.ssp.write(out, s);
assert_istrue(NFlow.ssp.validate(out));
s2 = NFlow.ssp.read(out);
assert_isequal(sort(s2.resources), sort(s.resources));
A = tempname(); mkdir(A); unzip(src, A);
B = tempname(); mkdir(B); unzip(out, B);
assert_isequal(nelson.nflow.internal.sspTreeDiff(fullfile(A, 'SystemStructure.ssd'), fullfile(B, ...
  'SystemStructure.ssd')), '');
rmdir(A, 's');
rmdir(B, 's');
delete(out);
%=============================================================================
% An SSP 2.0 description is rewritten unchanged.
src = [modulepath('nflow_ssp'), '/tests/data/v2_mappable.ssd'];
out = [tempname(), '.ssd'];
NFlow.ssp.write(out, NFlow.ssp.read(src));
assert_isequal(nelson.nflow.internal.sspTreeDiff(src, out), '');
delete(out);
%=============================================================================
