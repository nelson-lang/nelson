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
% DeadZoneDynamic: the port order up, u, lo, a zone given by signals, a
% vector input with scalar limits, and the generated code against the
% simulator when a toolchain is present.
%=============================================================================
[hasC, hasRust] = nelson.nflow.internal.codegenSupport('DeadZoneDynamic');
assert_istrue(hasC);
assert_istrue(hasRust);
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
t = (0:10)' * 0.1;
%=============================================================================
% u = 2t - 1 (ramp from -1 to 1), up = 0.5, lo = 0.4 - t (a falling limit).
u = 2 * t - 1;
up = 0.5 * ones(size(t));
lo = 0.4 - t;
blocks = {blk('r', 'Ramp', 0, 1, struct('slope', 2, 'start', 0)), ...
    blk('m1', 'Bias', 1, 1, struct('Bias', -1)), ...
    blk('cu', 'Constant', 0, 1, struct('Value', 0.5)), ...
    blk('rl', 'Ramp', 0, 1, struct('slope', -1, 'start', 0)), ...
    blk('m2', 'Bias', 1, 1, struct('Bias', 0.4)), ...
    blk('b', 'DeadZoneDynamic', 3, 1, struct())};
wires = {cn('r', 'm1', 0, 0), cn('rl', 'm2', 0, 0), cn('cu', 'b', 0, 0), cn('m1', 'b', 0, 1), cn('m2', 'b', 0, 2)};
dSig = nflow_blocks_block_diagram(blocks, wires, 'b', 1, 'nb_dzdyn_y');
[v, r] = nflow_blocks_run_diagram(dSig, 'nb_dzdyn_y1');
assert_isequal(r.status, 'done');
ref = zeros(size(u));
ref(u > up) = u(u > up) - up(u > up);
ref(u < lo) = u(u < lo) - lo(u < lo);
assert_isapprox(v{1}(:), ref, 1e-12);
%=============================================================================
% A vector u with scalar limits: element by element.
blocks = {blk('cu', 'Constant', 0, 1, struct('Value', 1)), ...
    blk('cv', 'Constant', 0, 1, struct('Value', [-3 0.25 2])), ...
    blk('cl', 'Constant', 0, 1, struct('Value', -1)), ...
    blk('b', 'DeadZoneDynamic', 3, 1, struct())};
wires = {cn('cu', 'b', 0, 0), cn('cv', 'b', 0, 1), cn('cl', 'b', 0, 2)};
dVec = nflow_blocks_block_diagram(blocks, wires, 'b', 1, 'nb_dzdyn_y');
[v, r] = nflow_blocks_run_diagram(dVec, 'nb_dzdyn_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}, repmat([-2 0 1], 11, 1), 1e-12);
%=============================================================================
f = nflow_blocks_write_json(dSig);
[~, fstem] = fileparts(f);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(isempty(strfind(src, '#error')));
nflow_codegenerate(f, tempdir(), false, 'rust');
src = fileread([tempdir(), fstem, '/src/lib.rs']);
assert_istrue(isempty(strfind(src, 'compile_error!')));
rmfile(f);
if isdir([tempdir(), fstem])
  rmdir([tempdir(), fstem], 's');
end
%=============================================================================
addpath(modulepath('nflow_engine', 'tests'));
for lang = {'C', 'rust'}
  if nelson.nflow.internal.codegenToolchain(lang{1})
    nflow_codegen_check_numeric(dSig, 'nb_dzdyn_num1', lang{1}, {'y1'}, {'nb_dzdyn_y1'}, 1e-9, 1e-9);
  end
end
%=============================================================================
