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
% Packages written by NFlow.ssp.export, as other SSP tools read them (the
% cross-validation of tests/crossvalidation):
% - the SSP 1.0 conversion keeps the connections to the connectors of the
%   system itself;
% - an imported component keeps the connectors it declared: its other FMU
%   inputs and outputs are not exported, so a round trip keeps its ports;
% - the FMUs of the bundled GainChain.ssp carry the Windows x86_64 and ARM64
%   binaries, and build from their sources on another platform (one
%   translation unit in buildDescription.xml).
%=============================================================================
fmiReady = false;
try
  fmiReady = nelson.nflow.internal.fmiAvailable();
catch
end
skip_testsuite(~fmiReady, 'nflow_fmi runtime not available');
ex = [modulepath('nflow_fmi', 'root'), '/examples'];
work = [tempname(), '_sspexport_interop'];
mkdir(work);
%=============================================================================
% SSP 1.0 export: the three connections to the root connectors are kept.
w1 = [work, '/ref'];
mkdir(w1);
ref = NFlow.ssp.import([ex, '/ReferenceFmus.ssd'], w1);
out0 = sim(ref);
ssp10 = [work, '/ReferenceFmus_10.ssp'];
[~, rep] = NFlow.ssp.export(ref, ssp10, 'SSPVersion', '1.0', 'Tolerant', true);
assert_isfalse(any(contains({rep.message}, 'removed with its end')));
assert_istrue(NFlow.ssp.validate(ssp10));
u = [work, '/ref10'];
unzip(ssp10, u);
txt = fileread([u, '/SystemStructure.ssd']);
assert_istrue(contains(txt, 'version="1.0"'));
for c = {'vdp_x0', 'ball_h', 'decay_x'}
  assert_istrue(contains(txt, ['endConnector="', c{1}, '"']));
end
% Re-imported, the 1.0 package gives the same trajectories.
w1b = [work, '/ref10_import'];
mkdir(w1b);
out1 = sim(NFlow.ssp.import(ssp10, w1b));
assert_isapprox(out1.vdp_x0(:), out0.vdp_x0(:), 1e-12);
assert_isapprox(out1.ball_h(:), out0.ball_h(:), 1e-12);
assert_isapprox(out1.decay_x(:), out0.decay_x(:), 1e-12);
%=============================================================================
% An imported component exports the connectors it declared, not every
% variable of its FMU: Gauge (Feedthrough, 16 inputs and 16 outputs) declares
% two inputs and two outputs.
w2 = [work, '/sc'];
mkdir(w2);
sc = NFlow.ssp.import([ex, '/SignalConditioning.ssd'], w2);
ssp20 = [work, '/SignalConditioning_20.ssp'];
NFlow.ssp.export(sc, ssp20);
u2 = [work, '/sc20'];
unzip(ssp20, u2);
txt = fileread([u2, '/SystemStructure.ssd']);
gauge = regexp(txt, '<ssd:Component name="Gauge".*?</ssd:Component>', 'match', 'once');
io = regexp(gauge, 'kind="(input|output)"', 'match');
assert_isequal(numel(io), 4);
assert_isfalse(contains(gauge, 'Binary_input'));
% The round trip keeps the ports of the block.
w2b = [work, '/sc20_import'];
mkdir(w2b);
m = jsondecode(fileread(NFlow.ssp.import(ssp20, w2b)));
blocks = m.blocks;
if ~iscell(blocks)
  blocks = num2cell(blocks);
end
g = blocks{find(cellfun(@(b) strcmp(b.id, 'Gauge'), blocks), 1)};
assert_isequal(g.inputs, 2);
assert_isequal(g.outputs, 2);
%=============================================================================
% GainChain.ssp: each FMU carries the binaries for Windows x86_64 and ARM64,
% lists one source file, and builds from it.
u3 = [work, '/gc'];
unzip([ex, '/GainChain.ssp'], u3);
for f = {'Source', 'Gain'}
  d = [u3, '/fmu_', f{1}];
  unzip([u3, '/resources/', f{1}, '.fmu'], d);
  assert_istrue(isfile([d, '/binaries/x86_64-windows/', f{1}, '.dll']));
  assert_istrue(isfile([d, '/binaries/aarch64-windows/', f{1}, '.dll']));
  bd = fileread([d, '/sources/buildDescription.xml']);
  assert_isequal(numel(regexp(bd, '<SourceFile ', 'match')), 1);
  built = [work, '/', f{1}, '_built.fmu'];
  NFlow.fmi.build([u3, '/resources/', f{1}, '.fmu'], built);
  assert_istrue(isfile(built));
end
w3 = [work, '/gc_import'];
mkdir(w3);
out3 = sim(NFlow.ssp.import([ex, '/GainChain.ssp'], w3));
% b = 2 * 3 once the gain has received the source output (one step).
assert_isequal(out3.b(2:end), 6 * ones(numel(out3.b) - 1, 1));
%=============================================================================
rmdir(work, 's');
%=============================================================================
