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
% ZeroPole: expanded into the TransferFcn of Gain * prod(s - Zeros) /
% prod(s - Poles) before the simulation; against that TransferFcn, parameter
% errors, C and Rust code generation and the compiled code against the
% simulator when a toolchain is present.
%=============================================================================
[hasC, hasRust] = nelson.nflow.internal.codegenSupport('ZeroPole');
assert_istrue(hasC);
assert_istrue(hasRust);
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
src = blk('s', 'Step', 0, 1, struct('Time', 0.2));
%=============================================================================
% 3 (s + 1) / ((s + 2)(s + 1 - 2i)(s + 1 + 2i)) = (3s + 3) / (s^3 + 4s^2 + 9s + 10).
d1 = nflow_blocks_block_diagram({src, blk('f', 'ZeroPole', 1, 1, ...
    struct('Zeros', -1, 'Poles', '[-2 -1+2i -1-2i]', 'Gain', 3))}, {cn('s', 'f', 0, 0)}, 'f', 1, 'nb_zp_y');
d1.format = 'nflow-3';
d1.solver = 'ode4';
d1.sampleTime = 0.01;
d1.duration = 8;
[v, r] = nflow_blocks_run_diagram(d1, 'nb_zp_y1');
assert_isequal(r.status, 'done');
d = d1;
d.blocks{2}.type = 'TransferFcn';
d.blocks{2}.params = struct('Numerator', [3 3], 'Denominator', [1 4 9 10]);
[w, r] = nflow_blocks_run_diagram(d, 'nb_zp_y1');
assert_isequal(r.status, 'done');
assert_isequal(size(v{1}), size(w{1}));
assert_isapprox(v{1}(:), w{1}(:), 1e-12);
% The steady state of the step response: 3 / 10.
assert_isapprox(v{1}(end), 0.3, 1e-3);
%=============================================================================
% Inside a subsystem, with a mask variable.
inner = struct();
inner.blocks = {blk('in1', 'Inport', 0, 1, struct('Port', 1)), ...
    blk('f', 'ZeroPole', 1, 1, struct('Zeros', -1, 'Poles', '[-2, -1+w*1i, -1-w*1i]', 'Gain', 3)), ...
    blk('out1', 'Outport', 1, 0, struct('Port', 1))};
inner.connections = {cn('in1', 'f', 0, 0), cn('f', 'out1', 0, 0)};
d = d1;
d.variables = struct('w', 2);
d.blocks{2} = blk('f', 'SubSystem', 1, 1, struct('subsystem', inner));
[x, r] = nflow_blocks_run_diagram(d, 'nb_zp_y1');
assert_isequal(r.status, 'done');
assert_isapprox(x{1}(:), v{1}(:), 1e-12);
%=============================================================================
% Errors name the block.
d = d1;
d.blocks{2}.params.Zeros = [-1 -2 -3 -4];
[~, r] = nflow_blocks_run_diagram(d, 'nb_zp_y1');
assert_isequal(r.status, 'error');
assert_istrue(~isempty(strfind(r.reason, 'improper')));
d = d1;
d.blocks{2}.params.Poles = '[-1+2i, -2]';
[~, r] = nflow_blocks_run_diagram(d, 'nb_zp_y1');
assert_isequal(r.status, 'error');
assert_istrue(~isempty(strfind(r.reason, 'conjugate')));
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
    nflow_codegen_check_numeric(d1, 'nb_zp_num1', lang{1}, {'y1'}, {'nb_zp_y1'}, 1e-9, 1e-9);
  end
end
%=============================================================================
