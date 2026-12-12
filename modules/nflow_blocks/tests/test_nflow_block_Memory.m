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
% Memory: the input of the previous major step against the analytic output
% (scalar, vector initial condition, inherited sample time), the parameter
% errors, C and Rust code generation, and the compiled code against the
% simulator when a toolchain is present.
%=============================================================================
[hasC, hasRust] = nelson.nflow.internal.codegenSupport('Memory');
assert_istrue(hasC);
assert_istrue(hasRust);
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
t = (0:10)' * 0.1;
%=============================================================================
% Scalar: y(0) = InitialCondition, y(n) = u(n-1).
dScalar = nflow_blocks_block_diagram({blk('r', 'Ramp', 0, 1, struct('slope', 1, 'start', 0)), ...
    blk('b', 'Memory', 1, 1, struct('InitialCondition', 5))}, {cn('r', 'b', 0, 0)}, 'b', 1, 'nb_mem_y');
[v, r] = nflow_blocks_run_diagram(dScalar, 'nb_mem_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), [5; t(1:end - 1)], 1e-12);
%=============================================================================
% Vector: one initial value per element.
dVector = nflow_blocks_block_diagram({blk('c', 'Constant', 0, 1, struct('Value', [3 4])), ...
    blk('b', 'Memory', 1, 1, struct('InitialCondition', [1 2]))}, {cn('c', 'b', 0, 0)}, 'b', 1, 'nb_mem_y');
[v, r] = nflow_blocks_run_diagram(dVector, 'nb_mem_y1');
assert_isequal(r.status, 'done');
assert_isequal(size(v{1}), [11 2]);
assert_isapprox(v{1}(1, :), [1 2], 1e-12);
assert_isapprox(v{1}(2:end, :), repmat([3 4], 10, 1), 1e-12);
%=============================================================================
% InheritSampleTime: the Memory takes the 0.3 s rate of the hold that drives
% it and delays by one sample of that rate; off, it delays by one base step.
z = 0.3 * floor(t / 0.3 + 1e-9);
blocks = {blk('r', 'Ramp', 0, 1, struct('slope', 1, 'start', 0)), ...
    blk('h', 'ZeroOrderHold', 1, 1, struct('SampleTime', 0.3)), ...
    blk('b', 'Memory', 1, 1, struct('InitialCondition', -1, 'InheritSampleTime', true))};
dInherit = nflow_blocks_block_diagram(blocks, {cn('r', 'h', 0, 0), cn('h', 'b', 0, 0)}, 'b', 1, 'nb_mem_y');
[v, r] = nflow_blocks_run_diagram(dInherit, 'nb_mem_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), [-1; -1; -1; 0; 0; 0; 0.3; 0.3; 0.3; 0.6; 0.6], 1e-9);
d = dInherit;
d.blocks{3}.params.InheritSampleTime = false;
[v, r] = nflow_blocks_run_diagram(d, 'nb_mem_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), [-1; z(1:end - 1)], 1e-9);
%=============================================================================
% Parameter errors are reported, never ignored.
d = dScalar;
d.blocks{2}.params.InitialCondition = [1 2 3];
[~, r] = nflow_blocks_run_diagram(d, 'nb_mem_y1');
assert_isequal(r.status, 'error');
d = dScalar;
d.blocks{2}.params.InheritSampleTime = 'sometimes';
[~, r] = nflow_blocks_run_diagram(d, 'nb_mem_y1');
assert_isequal(r.status, 'error');
%=============================================================================
f = nflow_blocks_write_json(dScalar);
[~, fstem] = fileparts(f);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(isempty(strfind(src, 'unknown:')));
nflow_codegenerate(f, tempdir(), false, 'rust');
src = fileread([tempdir(), fstem, '/src/lib.rs']);
assert_istrue(isempty(strfind(src, 'unknown:')));
rmfile(f);
if isdir([tempdir(), fstem])
  rmdir([tempdir(), fstem], 's');
end
%=============================================================================
addpath(modulepath('nflow_engine', 'tests'));
for lang = {'C', 'rust'}
  if nelson.nflow.internal.codegenToolchain(lang{1})
    nflow_codegen_check_numeric(dScalar, 'nb_mem_num1', lang{1}, {'y1'}, {'nb_mem_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dInherit, 'nb_mem_num2', lang{1}, {'y1'}, {'nb_mem_y1'}, 1e-9, 1e-9);
  end
end
%=============================================================================
