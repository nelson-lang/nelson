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
% DiscreteDerivative: y(k) = K*u(k)/Ts - K*u(k-1)/Ts with K*u(-1)/Ts =
% ICPrevScaledInput, against the hand computation, C and Rust code generation
% and the compiled code against the simulator when a toolchain is present.
%=============================================================================
[hasC, hasRust] = nelson.nflow.internal.codegenSupport('DiscreteDerivative');
assert_istrue(hasC);
assert_istrue(hasRust);
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
src = blk('s', 'Sin', 0, 1, struct('Amplitude', 1, 'Frequency', 3, 'Phase', 0.2));
t = (0:10)' * 0.1;
u = sin(3 * t + 0.2);
%=============================================================================
% K = 2, Ts = 0.1 (the model step), K*u(-1)/Ts = 3.
d1 = nflow_blocks_block_diagram({src, blk('f', 'DiscreteDerivative', 1, 1, ...
    struct('gainval', 2, 'ICPrevScaledInput', 3, 'SampleTime', -1))}, {cn('s', 'f', 0, 0)}, 'f', 1, 'nb_dder_y');
d1.format = 'nflow-3';
[v, r] = nflow_blocks_run_diagram(d1, 'nb_dder_y1');
assert_isequal(r.status, 'done');
scaled = 2 * u / 0.1;
assert_isapprox(v{1}(:), scaled - [3; scaled(1:end - 1)], 1e-9);
%=============================================================================
% Ts = 0.2: one sample every two steps, held in between.
d2 = d1;
d2.blocks{2}.params.SampleTime = 0.2;
d2.blocks{2}.params.ICPrevScaledInput = 0;
[v, r] = nflow_blocks_run_diagram(d2, 'nb_dder_y1');
assert_isequal(r.status, 'done');
us = u(1:2:end);
ys = 2 * (us - [0; us(1:end - 1)]) / 0.2;
assert_isapprox(v{1}(:), ys([1 1 2 2 3 3 4 4 5 5 6]), 1e-9);
%=============================================================================
% Vector: one initial value per element.
d3 = nflow_blocks_block_diagram({blk('c', 'Constant', 0, 1, struct('Value', [1 2])), ...
    blk('f', 'DiscreteDerivative', 1, 1, struct('gainval', 1, 'ICPrevScaledInput', [4 5]))}, ...
    {cn('c', 'f', 0, 0)}, 'f', 1, 'nb_dder_y');
d3.format = 'nflow-3';
[v, r] = nflow_blocks_run_diagram(d3, 'nb_dder_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(1, :), [10 20] - [4 5], 1e-9);
assert_isapprox(v{1}(2:end, :), zeros(10, 2), 1e-9);
%=============================================================================
d = d1;
d.blocks{2}.params.ICPrevScaledInput = [1 2 3];
[~, r] = nflow_blocks_run_diagram(d, 'nb_dder_y1');
assert_isequal(r.status, 'error');
%=============================================================================
% C and Rust code generation, and the compiled code against the simulator.
f = nflow_blocks_write_json(d1);
[~, fstem] = fileparts(f);
nflow_codegenerate(f, tempdir(), false, 'C');
txt = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(isempty(strfind(txt, 'unknown:')));
assert_istrue(isempty(strfind(txt, '#error')));
nflow_codegenerate(f, tempdir(), false, 'rust');
txt = fileread([tempdir(), fstem, '/src/lib.rs']);
assert_istrue(isempty(strfind(txt, 'unknown:')));
assert_istrue(isempty(strfind(txt, 'compile_error!')));
rmfile(f);
if isdir([tempdir(), fstem])
  rmdir([tempdir(), fstem], 's');
end
addpath(modulepath('nflow_engine', 'tests'));
for lang = {'C', 'rust'}
  if nelson.nflow.internal.codegenToolchain(lang{1})
    nflow_codegen_check_numeric(d1, 'nb_dder_num1', lang{1}, {'y1'}, {'nb_dder_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(d2, 'nb_dder_num2', lang{1}, {'y1'}, {'nb_dder_y1'}, 1e-9, 1e-9);
  end
end
%=============================================================================
