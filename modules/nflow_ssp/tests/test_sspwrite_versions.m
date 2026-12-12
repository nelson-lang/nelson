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
% Writing SSP 2.0 content as SSP 1.0 and back.
%=============================================================================
D = [modulepath('nflow_ssp'), '/tests/data/'];
C = [modulepath('nflow_ssp'), '/tests/corpus/'];
W = tempname();
mkdir(W);
%=============================================================================
% Content that SSP 1.0 can represent: strict mode succeeds. Types and
% connector kinds are mapped, MetaData moves into the downgrade record.
src = [D, 'v2_mappable.ssd'];
out10 = fullfile(W, 'mappable10.ssd');
diags = NFlow.ssp.write(out10, NFlow.ssp.read(src), 'SSPVersion', '1.0');
assert_istrue(NFlow.ssp.validate(out10));
txt = fileread(out10);
assert_istrue(contains(txt, 'version="1.0"'));
assert_istrue(contains(txt, 'org.nelson.nflow'));
% Outside the downgrade record, no SSP 2.0 construct is left.
body = regexprep(txt, '<ssd:Annotations>.*</ssd:Annotations>', '');
assert_istrue(~contains(body, 'Float64'));
assert_istrue(~contains(body, 'structuralParameter'));
assert_istrue(~contains(body, 'systemInnerX'));
assert_istrue(~contains(body, 'MetaData'));
assert_istrue(~any(strcmp({diags.level}, 'error')));
assert_istrue(any(strcmp({diags.code}, 'mappedConnectorKind')) || any(strcmp({diags.level}, 'info')));
s10 = NFlow.ssp.read(out10);
assert_isequal(s10.version, '1.0');
assert_isequal(s10.ssd.system.connectors(3).kind, 'parameter');
assert_isequal(s10.ssd.system.connectors(4).kind, 'inout');
% Back to SSP 2.0: the record restores the original exactly.
out20 = fullfile(W, 'mappable20.ssd');
diags = NFlow.ssp.write(out20, s10, 'SSPVersion', '2.0');
assert_istrue(NFlow.ssp.validate(out20));
assert_isequal(nelson.nflow.internal.sspTreeDiff(src, out20), '');
assert_istrue(any(strcmp({diags.code}, 'restored')));
%=============================================================================
% Content that SSP 1.0 cannot represent: strict mode refuses and writes
% nothing.
src = [D, 'v2_lossy.ssd'];
out10 = fullfile(W, 'lossy10.ssd');
failed = false;
try
  NFlow.ssp.write(out10, NFlow.ssp.read(src), 'SSPVersion', '1.0');
catch e
  failed = true;
  assert_isequal(e.identifier, 'Nelson:nflow_ssp:strictConversion');
  assert_istrue(contains(e.message, '''Tolerant'', true'));
end
assert_istrue(failed);
assert_isfalse(isfile(out10));
% DryRun reports the same problems without writing or raising.
diags = NFlow.ssp.write(out10, NFlow.ssp.read(src), 'SSPVersion', '1.0', 'DryRun', true);
assert_istrue(any(strcmp({diags.level}, 'error')));
assert_isfalse(isfile(out10));
% Tolerant mode writes a valid SSP 1.0 file and records what was dropped.
diags = NFlow.ssp.write(out10, NFlow.ssp.read(src), 'SSPVersion', '1.0', 'Tolerant', true);
assert_istrue(NFlow.ssp.validate(out10));
assert_istrue(any(strcmp({diags.level}, 'warning')));
s10 = NFlow.ssp.read(out10);
assert_isequal(s10.version, '1.0');
assert_istrue(any(strcmp({s10.diagnostics.code}, 'downgradeRecord')));
% ... and writing it back as SSP 2.0 restores the original.
out20 = fullfile(W, 'lossy20.ssd');
NFlow.ssp.write(out20, s10, 'SSPVersion', '2.0');
assert_istrue(NFlow.ssp.validate(out20));
assert_isequal(nelson.nflow.internal.sspTreeDiff(src, out20), '');
%=============================================================================
% SSP 1.0 content upgrades to a valid SSP 2.0 file.
src = [C, 'libcosim/linear_transformation/SystemStructure.ssd'];
sub = fullfile(W, 'up');
mkdir(sub);
out20 = fullfile(sub, 'SystemStructure.ssd');
NFlow.ssp.write(out20, NFlow.ssp.read(src), 'SSPVersion', '2.0');
assert_istrue(NFlow.ssp.validate(out20));
s20 = NFlow.ssp.read(out20);
assert_isequal(s20.version, '2.0');
%=============================================================================
% Option errors.
failed = false;
try
  NFlow.ssp.write(fullfile(W, 'x.ssd'), s20, 'SSPVersion', '3.0');
catch e
  failed = true;
  assert_isequal(e.identifier, 'Nelson:nflow_ssp:invalidVersion');
end
assert_istrue(failed);
failed = false;
try
  NFlow.ssp.write(fullfile(W, 'x.txt'), s20);
catch e
  failed = true;
  assert_isequal(e.identifier, 'Nelson:nflow_ssp:unsupportedFile');
end
assert_istrue(failed);
%=============================================================================
rmdir(W, 's');
%=============================================================================
