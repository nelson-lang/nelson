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
D = [modulepath('nflow_ssp'), '/tests/data/'];
%=============================================================================
% Valid files: SSP 1.0 package and descriptions, SSP 2.0 descriptions.
for f = {[C, 'fmu_manipulation_toolbox/bouncing.ssp'], [C, 'libcosim/linear_transformation/SystemStructure.ssd'], ...
    [C, 'ecos/quarter_truck/SystemStructure.ssd'], [D, 'v2_mappable.ssd'], [D, 'v2_lossy.ssd']}
  [valid, report] = NFlow.ssp.validate(f{1});
  assert_istrue(valid);
  assert_istrue(isempty(report) || ~any(strcmp({report.level}, 'error')));
end
%=============================================================================
W = tempname();
mkdir(W);
ns = [' xmlns:ssd="http://ssp-standard.org/SSP1/SystemStructureDescription"', ...
  ' xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon"'];
%=============================================================================
% Malformed XML.
f = fullfile(W, 'bad_xml.ssd');
fid = fopen(f, 'wt'); fprintf(fid, '<ssd:SystemStructureDescription'); fclose(fid);
[valid, report] = NFlow.ssp.validate(f);
assert_isfalse(valid);
assert_isequal(report(1).check, 'xml');
%=============================================================================
% Unsupported version.
f = fullfile(W, 'bad_version.ssd');
fid = fopen(f, 'wt');
fprintf(fid, '<ssd:SystemStructureDescription version="3.0" name="x"%s><ssd:System name="s"/></ssd:SystemStructureDescription>', ns);
fclose(fid);
[valid, report] = NFlow.ssp.validate(f);
assert_isfalse(valid);
assert_isequal(report(1).check, 'version');
%=============================================================================
% Schema violation (element in the wrong place).
f = fullfile(W, 'bad_schema.ssd');
fid = fopen(f, 'wt');
fprintf(fid, '<ssd:SystemStructureDescription version="1.0" name="x"%s><ssd:System name="s"><ssd:Unknown/></ssd:System></ssd:SystemStructureDescription>', ns);
fclose(fid);
[valid, report] = NFlow.ssp.validate(f);
assert_isfalse(valid);
assert_istrue(any(strcmp({report.check}, 'schema')));
assert_istrue(report(1).line > 0);
%=============================================================================
% Structural rules: duplicate names and unknown connection end points.
f = fullfile(W, 'bad_structure.ssd');
fid = fopen(f, 'wt');
fprintf(fid, ['<ssd:SystemStructureDescription version="2.0" name="x"%s><ssd:System name="s">', ...
  '<ssd:Connectors><ssd:Connector name="u" kind="input"/><ssd:Connector name="u" kind="output"/></ssd:Connectors>', ...
  '<ssd:Connections><ssd:Connection startConnector="u" endElement="nowhere" endConnector="a"/>', ...
  '<ssd:Connection startConnector="u" endConnector="missing"/></ssd:Connections>', ...
  '</ssd:System></ssd:SystemStructureDescription>'], ns);
fclose(fid);
[valid, report] = NFlow.ssp.validate(f);
assert_isfalse(valid);
msgs = {report(strcmp({report.check}, 'structure')).message};
assert_istrue(any(contains(msgs, 'duplicate connector name ''u''')));
assert_istrue(any(contains(msgs, 'unknown element ''nowhere''')));
assert_istrue(any(contains(msgs, 'unknown connector ''missing''')));
%=============================================================================
% A package without SystemStructure.ssd.
stage = fullfile(W, 'stage');
mkdir(stage);
copyfile([D, 'v2_mappable.ssd'], fullfile(stage, 'Other.ssd'));
pkg = fullfile(W, 'novariant.ssp');
zip(pkg, {fullfile(stage, 'Other.ssd')}, stage);
[valid, report] = NFlow.ssp.validate(pkg);
assert_isfalse(valid);
assert_isequal(report(1).check, 'package');
%=============================================================================
rmdir(W, 's');
%=============================================================================
