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
% DiscreteFir: the explicit sum of the weighted past inputs, initial states
% (the previous inputs), C and Rust code generation and the compiled code
% against the simulator when a toolchain is present.
%=============================================================================
[hasC, hasRust] = nelson.nflow.internal.codegenSupport('DiscreteFir');
assert_istrue(hasC);
assert_istrue(hasRust);
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
src = blk('s', 'Sin', 0, 1, struct('Amplitude', 1, 'Frequency', 3, 'Phase', 0.2));
t = (0:10)' * 0.1;
u = sin(3 * t + 0.2);
h = [0.5 -0.25 0.125 2];
%=============================================================================
% Against the explicit sum y(k) = sum h(i) u(k-i).
d1 = nflow_blocks_block_diagram({src, blk('f', 'DiscreteFir', 1, 1, ...
    struct('Coefficients', h, 'SampleTime', -1))}, {cn('s', 'f', 0, 0)}, 'f', 1, 'nb_dfir_y');
d1.format = 'nflow-3';
[v, r] = nflow_blocks_run_diagram(d1, 'nb_dfir_y1');
assert_isequal(r.status, 'done');
ref = zeros(size(u));
for k = 1:numel(u)
  for i = 1:min(k, numel(h))
    ref(k) = ref(k) + h(i) * u(k - i + 1);
  end
end
assert_isapprox(v{1}(:), ref, 1e-12);
assert_isapprox(v{1}(:), filter(h, 1, u), 1e-12);
%=============================================================================
% Initial states: the previous inputs u(-1) = 4, u(-2) = 5, u(-3) = 6.
d2 = d1;
d2.blocks{2}.params.InitialStates = [4 5 6];
[v, r] = nflow_blocks_run_diagram(d2, 'nb_dfir_y1');
assert_isequal(r.status, 'done');
ue = [6; 5; 4; u];
ref = zeros(size(u));
for k = 1:numel(u)
  ref(k) = h * ue(k + 3:-1:k);
end
assert_isapprox(v{1}(:), ref, 1e-12);
%=============================================================================
d = d1;
d.blocks{2}.params.InitialStates = [1 2];
[~, r] = nflow_blocks_run_diagram(d, 'nb_dfir_y1');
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
    nflow_codegen_check_numeric(d1, 'nb_dfir_num1', lang{1}, {'y1'}, {'nb_dfir_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(d2, 'nb_dfir_num2', lang{1}, {'y1'}, {'nb_dfir_y1'}, 1e-9, 1e-9);
  end
end
%=============================================================================
