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
% DiscreteZeroPole: Gain * prod(z - Zeros) / prod(z - Poles) against the
% transfer function of the expanded polynomials, complex poles, parameter
% errors, C and Rust code generation and the compiled code against the
% simulator when a toolchain is present.
%=============================================================================
[hasC, hasRust] = nelson.nflow.internal.codegenSupport('DiscreteZeroPole');
assert_istrue(hasC);
assert_istrue(hasRust);
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
src = blk('s', 'Sin', 0, 1, struct('Amplitude', 1, 'Frequency', 3, 'Phase', 0.2));
t = (0:10)' * 0.1;
u = sin(3 * t + 0.2);
%=============================================================================
% 2 (z - 0.5) / ((z - 0.3 - 0.4i)(z - 0.3 + 0.4i)) = (2 z^-1 - z^-2) / (1 - 0.6 z^-1 + 0.25 z^-2).
d1 = nflow_blocks_block_diagram({src, blk('f', 'DiscreteZeroPole', 1, 1, ...
    struct('Zeros', 0.5, 'Poles', '[0.3+0.4i, 0.3-0.4i]', 'Gain', 2, 'SampleTime', -1))}, ...
    {cn('s', 'f', 0, 0)}, 'f', 1, 'nb_dzp_y');
d1.format = 'nflow-3';
[v, r] = nflow_blocks_run_diagram(d1, 'nb_dzp_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), filter([0 2 -1], [1 -0.6 0.25], u), 1e-12);
%=============================================================================
% Same values as numbers and with the variables of the model.
d2 = d1;
d2.variables = struct('pr', 0.3, 'pq', 0.4, 'K', 2);
d2.blocks{2}.params.Poles = '[pr + pq*1i, pr - pq*1i]';
d2.blocks{2}.params.Gain = 'K';
[w, r] = nflow_blocks_run_diagram(d2, 'nb_dzp_y1');
assert_isequal(r.status, 'done');
assert_isapprox(w{1}(:), v{1}(:), 1e-14);
%=============================================================================
d = d1;
d.blocks{2}.params.Poles = '[0.3+0.4i, 0.2]';
[~, r] = nflow_blocks_run_diagram(d, 'nb_dzp_y1');
assert_isequal(r.status, 'error');
d = d1;
d.blocks{2}.params.Zeros = [0.1 0.2 0.3];
[~, r] = nflow_blocks_run_diagram(d, 'nb_dzp_y1');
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
    nflow_codegen_check_numeric(d1, 'nb_dzp_num1', lang{1}, {'y1'}, {'nb_dzp_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(d2, 'nb_dzp_num2', lang{1}, {'y1'}, {'nb_dzp_y1'}, 1e-9, 1e-9);
  end
end
%=============================================================================
