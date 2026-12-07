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
C = [modulepath('nflow_ssp'), '/tests/corpus/'];
%=============================================================================
% A package: the default variant, its components and resources.
s = NFlow.ssp.read([C, 'fmu_manipulation_toolbox/bouncing.ssp']);
assert_istrue(s.isPackage);
assert_isequal(s.version, '1.0');
assert_isequal(s.variant, 'SystemStructure.ssd');
assert_isequal(s.variants, {'SystemStructure.ssd'});
assert_isequal(numel(s.ssd.system.elements), 2);
assert_istrue(any(strcmp(s.resources, 'resources/bb_position.fmu')));
assert_istrue(any(strcmp(s.resources, 'resources/bb_velocity.fmu')));
%=============================================================================
% A description with external parameter values (.ssv).
s = NFlow.ssp.read([C, 'libcosim/linear_transformation/SystemStructure.ssd']);
assert_istrue(~s.isPackage);
assert_isequal(s.variant, 'SystemStructure.ssd');
sys = s.ssd.system;
nb = numel(sys.parameterBindings);
for k = 1:numel(sys.elements)
  nb = nb + numel(sys.elements(k).parameterBindings);
end
assert_istrue(nb > 0);
%=============================================================================
% SSP 2.0 constructs are read.
s = NFlow.ssp.read([modulepath('nflow_ssp'), '/tests/data/v2_mappable.ssd']);
assert_isequal(s.version, '2.0');
assert_isequal(s.ssd.name, 'mappable');
assert_isequal(numel(s.ssd.system.connectors), 4);
assert_isequal(numel(s.ssd.system.elements), 1);
assert_isequal(s.ssd.system.elements(1).kind, 'System');
assert_isequal(numel(s.ssd.system.connections), 2);
%=============================================================================
% A package with two variants: the default one, then a named one.
stage = tempname();
mkdir(stage);
src = [modulepath('nflow_ssp'), '/tests/data/'];
copyfile([src, 'v2_mappable.ssd'], [stage, '/SystemStructure.ssd']);
copyfile([src, 'v2_lossy.ssd'], [stage, '/Lossy.ssd']);
pkg = [tempname(), '.ssp'];
zip(pkg, {[stage, '/SystemStructure.ssd'], [stage, '/Lossy.ssd']}, stage);
s = NFlow.ssp.read(pkg);
assert_isequal(s.variant, 'SystemStructure.ssd');
assert_isequal(sort(s.variants), {'Lossy.ssd', 'SystemStructure.ssd'});
assert_isequal(s.ssd.name, 'mappable');
s = NFlow.ssp.read(pkg, 'Variant', 'Lossy.ssd');
assert_isequal(s.variant, 'Lossy.ssd');
assert_isequal(s.ssd.name, 'lossy');
failed = false;
try
  NFlow.ssp.read(pkg, 'Variant', 'Missing.ssd');
catch e
  failed = true;
  assert_isequal(e.identifier, 'Nelson:nflow_ssp:unknownVariant');
end
assert_istrue(failed);
delete(pkg);
rmdir(stage, 's');
%=============================================================================
% Every file of the corpus reads without error.
files = {'ecos/dp_ship/SystemStructure.ssd', 'ecos/quarter_truck/SystemStructure.ssd', ...
  'libcosim/demo/SystemStructure.ssd', 'libcosim/demo/no_algorithm_element/SystemStructure.ssd', ...
  'libcosim/demo/proxy/SystemStructure.ssd', 'pyssp_standard/embrace/SystemStructure.ssd', ...
  'ssp4sim/embrace_scen/SystemStructure.ssd', 'ssp4sim/references/SystemStructure.ssd', ...
  'ssp4sim/references/SystemStructure_short.ssd'};
for k = 1:numel(files)
  s = NFlow.ssp.read([C, files{k}]);
  assert_istrue(isstruct(s.ssd.system));
  assert_istrue(any(strcmp(s.version, {'1.0', '2.0'})));
end
%=============================================================================
% Errors.
failed = false;
try
  NFlow.ssp.read([tempname(), '.ssp']);
catch e
  failed = true;
end
assert_istrue(failed);
f = [tempname(), '.txt'];
fid = fopen(f, 'wt');
fprintf(fid, 'x');
fclose(fid);
failed = false;
try
  NFlow.ssp.read(f);
catch e
  failed = true;
  assert_isequal(e.identifier, 'Nelson:nflow_ssp:unsupportedFile');
end
assert_istrue(failed);
delete(f);
%=============================================================================
