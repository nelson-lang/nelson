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
% <--TIMEOUT 600-->
%=============================================================================
% Sin and DiscretePulseGenerator: Bias, the sample-based modes and the
% sampled time-based modes against their analytic values, the defaults that
% keep the former behaviour, C and Rust code generation and the compiled code
% against the simulator when a toolchain is present.
%=============================================================================
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
t = (0:20)' * 0.1;
k = (0:20)';
one = @(b) setfield(nflow_blocks_block_diagram({b}, {}, b.id, 1, 'nb_sp_y'), 'format', 'nflow-3');
%=============================================================================
% Sin, time based (default) with a Bias.
d1 = one(blk('s', 'Sin', 0, 1, struct('Amplitude', 2, 'Frequency', 3, 'Phase', 0.5, 'Bias', -1)));
d1.duration = 2;
[v, r] = nflow_blocks_run_diagram(d1, 'nb_sp_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 2 * sin(3 * t + 0.5) - 1, 1e-12);
%=============================================================================
% Sin, sample based: A sin(2 pi (k + Offset) / Samples) + Bias.
d2 = one(blk('s', 'Sin', 0, 1, struct('Amplitude', 3, 'SineType', 'Sample based', ...
    'Samples', 8, 'Offset', 2, 'Bias', 0.5, 'SampleTime', 0.1)));
d2.duration = 2;
[v, r] = nflow_blocks_run_diagram(d2, 'nb_sp_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 3 * sin(2 * pi * (k + 2) / 8) + 0.5, 1e-12);
%=============================================================================
% Sin, time based sampled every 0.3 s: the value of the last hit, held.
d3 = one(blk('s', 'Sin', 0, 1, struct('Amplitude', 1, 'Frequency', 2, 'SampleTime', 0.3)));
d3.duration = 2;
[v, r] = nflow_blocks_run_diagram(d3, 'nb_sp_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), sin(2 * 0.3 * floor(k / 3)), 1e-12);
%=============================================================================
% Pulse, sample based: Period 5, Width 2, PhaseDelay 3 samples.
d4 = one(blk('p', 'DiscretePulseGenerator', 0, 1, struct('PulseType', 'Sample based', ...
    'Amplitude', 4, 'Period', 5, 'Width', 2, 'PhaseDelay', 3, 'SampleTime', 0.1)));
d4.duration = 2;
[v, r] = nflow_blocks_run_diagram(d4, 'nb_sp_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 4 * ((k >= 3) & (mod(k - 3, 5) < 2)), 1e-12);
%=============================================================================
% Pulse, sample based at 0.2 s: each sample lasts two steps.
d5 = d4;
d5.blocks{1}.params.SampleTime = 0.2;
d5.blocks{1}.params.PhaseDelay = 1;
[v, r] = nflow_blocks_run_diagram(d5, 'nb_sp_y1');
assert_isequal(r.status, 'done');
ks = floor(k / 2);
assert_isapprox(v{1}(:), 4 * ((ks >= 1) & (mod(ks - 1, 5) < 2)), 1e-12);
%=============================================================================
% Pulse, time based: PhaseDelay adds to StartTime; the default keeps the
% former pulse.
d6 = one(blk('p', 'DiscretePulseGenerator', 0, 1, struct('Amplitude', 1, 'Period', 1, ...
    'Width', 50, 'StartTime', 0.25, 'PhaseDelay', 0.5)));
d6.sampleTime = 0.25;
d6.duration = 3;
[v, r] = nflow_blocks_run_diagram(d6, 'nb_sp_y1');
assert_isequal(r.status, 'done');
tq = (0:12)' * 0.25;
assert_isapprox(v{1}(:), double((tq >= 0.75) & (mod(tq - 0.75, 1) < 0.5)), 1e-12);
%=============================================================================
% Errors are reported, never ignored.
d = d2;
d.blocks{1}.params.SineType = 'sample';
[~, r] = nflow_blocks_run_diagram(d, 'nb_sp_y1');
assert_isequal(r.status, 'error');
d = d4;
d.blocks{1}.params.StartTime = 1;
[~, r] = nflow_blocks_run_diagram(d, 'nb_sp_y1');
assert_isequal(r.status, 'error');
%=============================================================================
addpath(modulepath('nflow_engine', 'tests'));
for lang = {'C', 'rust'}
  if __nflow_codegen_toolchain__(lang{1})
    nflow_codegen_check_numeric(d1, 'nb_sp_num1', lang{1}, {'y1'}, {'nb_sp_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(d2, 'nb_sp_num2', lang{1}, {'y1'}, {'nb_sp_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(d3, 'nb_sp_num3', lang{1}, {'y1'}, {'nb_sp_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(d4, 'nb_sp_num4', lang{1}, {'y1'}, {'nb_sp_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(d5, 'nb_sp_num5', lang{1}, {'y1'}, {'nb_sp_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(d6, 'nb_sp_num6', lang{1}, {'y1'}, {'nb_sp_y1'}, 1e-9, 1e-9);
  end
end
%=============================================================================
