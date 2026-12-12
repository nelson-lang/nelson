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
% Polar2Cart and Cart2Polar: the conversions element by element, a round trip,
% a vector input with a scalar one broadcast, and the generated code against
% the simulator when a toolchain is present.
%=============================================================================
for type = {'Polar2Cart', 'Cart2Polar'}
  [hasC, hasRust] = nelson.nflow.internal.codegenSupport(type{1});
  assert_istrue(hasC);
  assert_istrue(hasRust);
end
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
t = (0:10)' * 0.1;
%=============================================================================
% Polar to Cartesian: r = 2 + t, theta = 3t (rad).
r0 = 2 + t;
th = 3 * t;
blocks = {blk('rr', 'Ramp', 0, 1, struct('slope', 1, 'start', 0)), blk('rb', 'Bias', 1, 1, struct('Bias', 2)), ...
    blk('rt', 'Ramp', 0, 1, struct('slope', 3, 'start', 0)), blk('b', 'Polar2Cart', 2, 2, struct())};
dP2C = nflow_blocks_block_diagram(blocks, {cn('rr', 'rb', 0, 0), cn('rb', 'b', 0, 0), cn('rt', 'b', 0, 1)}, 'b', 2, 'nb_p2c_y');
[v, r] = nflow_blocks_run_diagram(dP2C, {'nb_p2c_y1', 'nb_p2c_y2'});
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), r0 .* cos(th), 1e-12);
assert_isapprox(v{2}(:), r0 .* sin(th), 1e-12);
%=============================================================================
% Cartesian to Polar: x = 1 - 2t, y = t - 0.3 (all four quadrants of atan2).
x = 1 - 2 * t;
y = t - 0.3;
blocks = {blk('rx', 'Ramp', 0, 1, struct('slope', -2, 'start', 0)), blk('bx', 'Bias', 1, 1, struct('Bias', 1)), ...
    blk('ry', 'Ramp', 0, 1, struct('slope', 1, 'start', 0)), blk('by', 'Bias', 1, 1, struct('Bias', -0.3)), ...
    blk('b', 'Cart2Polar', 2, 2, struct())};
wires = {cn('rx', 'bx', 0, 0), cn('ry', 'by', 0, 0), cn('bx', 'b', 0, 0), cn('by', 'b', 0, 1)};
dC2P = nflow_blocks_block_diagram(blocks, wires, 'b', 2, 'nb_c2p_y');
[v, r] = nflow_blocks_run_diagram(dC2P, {'nb_c2p_y1', 'nb_c2p_y2'});
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), sqrt(x .^ 2 + y .^ 2), 1e-12);
assert_isapprox(v{2}(:), atan2(y, x), 1e-12);
%=============================================================================
% A round trip polar -> Cartesian -> polar, with a vector radius and a scalar
% angle broadcast to it.
blocks = {blk('cr', 'Constant', 0, 1, struct('Value', [1 2 3])), blk('ct', 'Constant', 0, 1, struct('Value', 0.7)), ...
    blk('p', 'Polar2Cart', 2, 2, struct()), blk('b', 'Cart2Polar', 2, 2, struct())};
wires = {cn('cr', 'p', 0, 0), cn('ct', 'p', 0, 1), cn('p', 'b', 0, 0), cn('p', 'b', 1, 1)};
dTrip = nflow_blocks_block_diagram(blocks, wires, 'b', 2, 'nb_pc_y');
[v, r] = nflow_blocks_run_diagram(dTrip, {'nb_pc_y1', 'nb_pc_y2'});
assert_isequal(r.status, 'done');
assert_isapprox(v{1}, repmat([1 2 3], 11, 1), 1e-12);
assert_isapprox(v{2}, 0.7 * ones(11, 3), 1e-12);
%=============================================================================
f = nflow_blocks_write_json(dC2P);
[~, fstem] = fileparts(f);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(~isempty(strfind(src, 'atan2')));
nflow_codegenerate(f, tempdir(), false, 'rust');
src = fileread([tempdir(), fstem, '/src/lib.rs']);
assert_istrue(isempty(strfind(src, 'compile_error!')));
rmfile(f);
if isdir([tempdir(), fstem])
  rmdir([tempdir(), fstem], 's');
end
%=============================================================================
% The round trip split by a Demux (vector signals through two-output blocks).
dTripSplit = dTrip;
dTripSplit.blocks = [dTrip.blocks(1:4), {blk('dm', 'Demux', 1, 3, struct('Outputs', 3))}];
dTripSplit.connections = [dTrip.connections(1:4), {cn('b', 'dm', 1, 0)}];
dTripSplit = nflow_blocks_block_diagram(dTripSplit.blocks, dTripSplit.connections, 'dm', 3, 'nb_pcs_y');
[v, r] = nflow_blocks_run_diagram(dTripSplit, {'nb_pcs_y1', 'nb_pcs_y2', 'nb_pcs_y3'});
assert_isequal(r.status, 'done');
assert_isapprox([v{:}], 0.7 * ones(11, 3), 1e-12);
%=============================================================================
addpath(modulepath('nflow_engine', 'tests'));
for lang = {'C', 'rust'}
  if nelson.nflow.internal.codegenToolchain(lang{1})
    nflow_codegen_check_numeric(dP2C, 'nb_pc_num1', lang{1}, {'y1', 'y2'}, {'nb_p2c_y1', 'nb_p2c_y2'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dC2P, 'nb_pc_num2', lang{1}, {'y1', 'y2'}, {'nb_c2p_y1', 'nb_c2p_y2'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dTripSplit, 'nb_pc_num3', lang{1}, {'y1', 'y2', 'y3'}, {'nb_pcs_y1', 'nb_pcs_y2', 'nb_pcs_y3'}, 1e-9, 1e-9);
  end
end
%=============================================================================
