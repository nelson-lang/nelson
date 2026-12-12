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
% The SSP 2.0 description files shipped with the examples (ReferenceFmus.ssd
% with its ReferenceFmus.ssv parameter set, SignalConditioning.ssd) are valid,
% import into NFlow and simulate with the expected results.
%=============================================================================
skip_testsuite(~nelson.nflow.internal.fmiAvailable(), 'nflow_fmi runtime not available');
examples = [modulepath('nflow_fmi', 'root'), '/examples'];
%=============================================================================
% ReferenceFmus.ssd: three FMI 3.0 components parameterized by an .ssv file.
ssdFile = [examples, '/ReferenceFmus.ssd'];
assert_istrue(NFlow.ssp.validate(ssdFile));
info = NFlow.ssp.info(ssdFile);
assert_isequal(info.name, 'ReferenceFmus');
assert_isequal(info.version, '2.0');
assert_isequal({info.components.name}, {'VanDerPol', 'BouncingBall', 'Dahlquist'});
values = NFlow.ssp.readSsv([examples, '/ReferenceFmus.ssv']);
assert_isequal(values.VanDerPol_mu, 1.5);
assert_isequal(values.BouncingBall_e, 0.8);
assert_isequal(values.Dahlquist_k, 0.5);
work = tempname();
mkdir(work);
[nflowFile, report] = NFlow.ssp.import(ssdFile, work);
assert_isfalse(any(strcmp({report.level}, 'error')));
m = jsondecode(fileread(nflowFile));
blocks = m.blocks;
if ~iscell(blocks)
  blocks = num2cell(blocks);
end
ids = cellfun(@(b) b.id, blocks, 'UniformOutput', false);
vdp = blocks{strcmp(ids, 'VanDerPol')};
assert_isequal(vdp.type, 'fmu');
assert_isequal(vdp.params.parameterValues.mu, 1.5);
ball = blocks{strcmp(ids, 'BouncingBall')};
assert_isequal(ball.params.parameterValues.e, 0.8);
assert_isequal(blocks{strcmp(ids, 'Dahlquist')}.params.parameterValues.k, 0.5);
out = sim(nflowFile);
assert_isequal(out.tout(end), 5);
assert_istrue(all(isfinite(out.vdp_x0)));
assert_istrue(abs(max(out.ball_h) - 1) < 1e-12);
assert_istrue(min(out.ball_h) > -1e-6);
% Dahlquist, dx/dt = -k x with forward Euler (h = 0.1) and k = 0.5 from the .ssv.
assert_istrue(abs(out.decay_x(end) - 0.95 ^ 50) < 1e-9);
%=============================================================================
% SignalConditioning.ssd: a unit conversion and a linear transformation on the
% connections, and a component that declares only the ports it uses.
ssdFile = [examples, '/SignalConditioning.ssd'];
assert_istrue(NFlow.ssp.validate(ssdFile));
[nflowFile, report] = NFlow.ssp.import(ssdFile, work, 'Name', 'conditioning');
assert_isfalse(any(strcmp({report.level}, 'error')));
assert_istrue(any(strcmp({report.code}, 'unitConversion')));
assert_istrue(any(strcmp({report.code}, 'linearTransformation')));
m = jsondecode(fileread(nflowFile));
blocks = m.blocks;
if ~iscell(blocks)
  blocks = num2cell(blocks);
end
types = cellfun(@(b) b.type, blocks, 'UniformOutput', false);
assert_istrue(any(strcmp(types, 'UnitConversion')));
assert_istrue(any(strcmp(types, 'Gain')));
assert_istrue(any(strcmp(types, 'Bias')));
ids = cellfun(@(b) b.id, blocks, 'UniformOutput', false);
gauge = blocks{strcmp(ids, 'Gauge')};
assert_isequal(gauge.params.numInputs, 2);
assert_isequal(gauge.params.numOutputs, 2);
out = sim(nflowFile);
assert_isequal(out.tout(end), 3);
assert_isequal(out.height_mm(1), 1000);
assert_isequal(out.depth(1), 0);
% Both signals come from the same height: h [mm] / 1000 + (1 - h) = 1.
assert_istrue(max(abs(out.height_mm / 1000 + out.depth - 1)) < 1e-9);
%=============================================================================
rmdir(work, 's');
%=============================================================================
