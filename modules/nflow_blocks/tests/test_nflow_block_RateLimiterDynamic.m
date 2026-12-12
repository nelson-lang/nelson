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
% RateLimiterDynamic: y(0) = u(0), then the rise limited to up*dt and the
% fall to lo*dt per step (up, u, lo port order), slopes given by signals, a
% vector input, and the generated code against the simulator when a
% toolchain is present.
%=============================================================================
[hasC, hasRust] = nelson.nflow.internal.codegenSupport('RateLimiterDynamic');
assert_istrue(hasC);
assert_istrue(hasRust);
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
dt = 0.1;
%=============================================================================
% u: 0.5 at the start, 3 from 0.25 s, -2 from 0.65 s; up = 2, lo = -1 + t
% (the falling slope shrinks with the time).
OutU = [0.5 0.5 0.5 3 3 3 3 -2 -2 -2 -2];
t = (0:10)' * dt;
u = OutU(:);
up = 2 * ones(11, 1);
lo = -1 + t;
blocks = {blk('su', 'RepeatingSequenceStair', 0, 1, struct('OutValues', OutU)), ...
    blk('cu', 'Constant', 0, 1, struct('Value', 2)), ...
    blk('rl', 'Ramp', 0, 1, struct('slope', 1, 'start', 0)), ...
    blk('lo', 'Bias', 1, 1, struct('Bias', -1)), ...
    blk('b', 'RateLimiterDynamic', 3, 1, struct())};
wires = {cn('cu', 'b', 0, 0), cn('su', 'b', 0, 1), cn('rl', 'lo', 0, 0), cn('lo', 'b', 0, 2)};
dSig = nflow_blocks_block_diagram(blocks, wires, 'b', 1, 'nb_rld_y');
[v, r] = nflow_blocks_run_diagram(dSig, 'nb_rld_y1');
assert_isequal(r.status, 'done');
% Reference: y(1) = u(1); y(k) = min(max(u(k), y(k-1) + lo(k)*dt), y(k-1) + up(k)*dt).
ref = u;
for k = 2:11
  ref(k) = min(max(u(k), ref(k - 1) + lo(k) * dt), ref(k - 1) + up(k) * dt);
end
assert_isapprox(v{1}(:), ref, 1e-12);
% Spot values: y(0) = u(0) = 0.5, then +0.2 per step.
assert_isapprox(v{1}(1:4)', [0.5 0.5 0.5 0.7], 1e-12);
%=============================================================================
% A vector u with scalar slopes (the elements are split by a Demux for the
% comparison with the generated code).
OutV = [0 0 1 1 1 1 1 1 1 1 1];
blocks = {blk('cu', 'Constant', 0, 1, struct('Value', 3)), ...
    blk('su', 'RepeatingSequenceStair', 0, 1, struct('OutValues', OutV)), ...
    blk('g', 'Gain', 1, 1, struct('Gain', -1)), ...
    blk('mx', 'Mux', 2, 1, struct('Inputs', 2)), ...
    blk('cl', 'Constant', 0, 1, struct('Value', -2)), ...
    blk('b', 'RateLimiterDynamic', 3, 1, struct()), ...
    blk('dm', 'Demux', 1, 2, struct('Outputs', 2))};
wires = {cn('cu', 'b', 0, 0), cn('su', 'g', 0, 0), cn('su', 'mx', 0, 0), cn('g', 'mx', 0, 1), cn('mx', 'b', 0, 1), cn('cl', 'b', 0, 2), cn('b', 'dm', 0, 0)};
dVec = nflow_blocks_block_diagram(blocks, wires, 'dm', 2, 'nb_rld_v');
[v, r] = nflow_blocks_run_diagram(dVec, {'nb_rld_v1', 'nb_rld_v2'});
assert_isequal(r.status, 'done');
uv = [OutV(:), -OutV(:)];
ref = uv;
for k = 2:11
  ref(k, :) = min(max(uv(k, :), ref(k - 1, :) - 2 * dt), ref(k - 1, :) + 3 * dt);
end
assert_isapprox([v{1}(:), v{2}(:)], ref, 1e-12);
%=============================================================================
f = nflow_blocks_write_json(dSig);
[~, fstem] = fileparts(f);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(~isempty(strfind(src, 'rld_y_b')));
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
    nflow_codegen_check_numeric(dSig, 'nb_rld_num1', lang{1}, {'y1'}, {'nb_rld_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dVec, 'nb_rld_num2', lang{1}, {'y1', 'y2'}, {'nb_rld_v1', 'nb_rld_v2'}, 1e-9, 1e-9);
  end
end
%=============================================================================
