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
% DiscreteFilter: coefficients in ascending powers of z^-1 (the reading of
% filter()), initial states of the direct form II realization, parameter
% errors, C and Rust code generation and the compiled code against the
% simulator when a toolchain is present.
%=============================================================================
[hasC, hasRust] = nelson.nflow.internal.codegenSupport('DiscreteFilter');
assert_istrue(hasC);
assert_istrue(hasRust);
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
src = blk('s', 'Sin', 0, 1, struct('Amplitude', 1, 'Frequency', 3, 'Phase', 0.2));
t = (0:10)' * 0.1;
u = sin(3 * t + 0.2);
b = [1 0.4];
a = [1 -0.5 0.06];
%=============================================================================
% Against filter(b, a, u).
d1 = nflow_blocks_block_diagram({src, blk('f', 'DiscreteFilter', 1, 1, ...
    struct('Numerator', b, 'Denominator', a, 'SampleTime', -1))}, {cn('s', 'f', 0, 0)}, 'f', 1, 'nb_dfilt_y');
d1.format = 'nflow-3';
[v, r] = nflow_blocks_run_diagram(d1, 'nb_dfilt_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), filter(b, a, u), 1e-12);
%=============================================================================
% The same coefficients read in powers of z by DiscreteTransferFcn.
d = d1;
d.blocks{2}.type = 'DiscreteTransferFcn';
d.blocks{2}.params.Numerator = [1 0.4 0];
[w, r] = nflow_blocks_run_diagram(d, 'nb_dfilt_y1');
assert_isequal(r.status, 'done');
assert_isapprox(w{1}(:), v{1}(:), 1e-14);
%=============================================================================
% Initial states: w(-1) = 2, w(-2) = -1 of the direct form II realization.
d2 = d1;
d2.blocks{2}.params.InitialStates = [2 -1];
[v, r] = nflow_blocks_run_diagram(d2, 'nb_dfilt_y1');
assert_isequal(r.status, 'done');
ref = zeros(size(u));
w1 = 2;
w2 = -1;
for k = 1:numel(u)
  wk = u(k) - a(2) * w1 - a(3) * w2;
  ref(k) = b(1) * wk + b(2) * w1;
  w2 = w1;
  w1 = wk;
end
assert_isapprox(v{1}(:), ref, 1e-12);
%=============================================================================
% A slower sample time: one sample every 0.3 s, held in between.
d3 = d1;
d3.blocks{2}.params.SampleTime = 0.3;
[v, r] = nflow_blocks_run_diagram(d3, 'nb_dfilt_y1');
assert_isequal(r.status, 'done');
ys = filter(b, a, u(1:3:end));
assert_isapprox(v{1}(:), ys([1 1 1 2 2 2 3 3 3 4 4]), 1e-12);
%=============================================================================
% Parameter errors are reported, never ignored.
d = d1;
d.blocks{2}.params.Denominator = [0 1];
[~, r] = nflow_blocks_run_diagram(d, 'nb_dfilt_y1');
assert_isequal(r.status, 'error');
d = d1;
d.blocks{2}.params.InitialStates = [1 2 3];
[~, r] = nflow_blocks_run_diagram(d, 'nb_dfilt_y1');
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
    nflow_codegen_check_numeric(d1, 'nb_dfilt_num1', lang{1}, {'y1'}, {'nb_dfilt_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(d2, 'nb_dfilt_num2', lang{1}, {'y1'}, {'nb_dfilt_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(d3, 'nb_dfilt_num3', lang{1}, {'y1'}, {'nb_dfilt_y1'}, 1e-9, 1e-9);
  end
end
%=============================================================================
