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
% Gain with a vector gain: element-wise K.*u with scalar expansion on either
% side (a scalar input widens to the gain), the width mismatch and the matrix
% gain refused before the run, a gain given as an expression text or an array
% variable, the int64 and complex paths, and the generated code (a gain over
% an array variable included) against the simulator when a toolchain is
% present.
%=============================================================================
addpath(modulepath('nflow_blocks', 'tests'));
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
gainDiagram = @(u, k) nflow_blocks_block_diagram({blk('c', 'Constant', 0, 1, struct('Value', u)), ...
    blk('g', 'Gain', 1, 1, struct('Gain', k))}, {cn('c', 'g', 0, 0)}, 'g', 1, 'nb_gainvec_y');
%=============================================================================
% Scalar input, vector gain: the output takes the width of the gain.
[v, r] = nflow_blocks_run_diagram(gainDiagram(2, [1 -1]), 'nb_gainvec_y1');
assert_isequal(r.status, 'done');
assert_isequal(v{1}(1, :), [2 -2]);
assert_isequal(size(v{1}, 2), 2);
%=============================================================================
% Vector input, vector gain of the same width: element by element.
[v, r] = nflow_blocks_run_diagram(gainDiagram([2 3], [1 -1]), 'nb_gainvec_y1');
assert_isequal(r.status, 'done');
assert_isequal(v{1}(1, :), [2 -3]);
%=============================================================================
% Vector input, scalar gain (unchanged behavior).
[v, r] = nflow_blocks_run_diagram(gainDiagram([2 3], 5), 'nb_gainvec_y1');
assert_isequal(r.status, 'done');
assert_isequal(v{1}(1, :), [10 15]);
%=============================================================================
% Unequal widths: refused before the run, naming the block and both sizes.
[v, r] = nflow_blocks_run_diagram(gainDiagram([2 3], [1 -1 4]), 'nb_gainvec_y1');
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, '''g'''));
assert_istrue(contains(r.reason, '3 elements'));
assert_istrue(contains(r.reason, '2 elements'));
assert_istrue(isempty(v{1}));
%=============================================================================
% A matrix gain is refused (element-wise K.*u takes a scalar or a vector).
[v, r] = nflow_blocks_run_diagram(gainDiagram([2 3], '[1 2; 3 4]'), 'nb_gainvec_y1');
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'matrix'));
%=============================================================================
% The gain as an expression text, an array variable, an expression over it.
[v, r] = nflow_blocks_run_diagram(gainDiagram(2, '[1 -1]'), 'nb_gainvec_y1');
assert_isequal(r.status, 'done');
assert_isequal(v{1}(1, :), [2 -2]);
[v, r] = nflow_blocks_run_diagram(gainDiagram([2 3], '[1 -1]'), 'nb_gainvec_y1');
assert_isequal(r.status, 'done');
assert_isequal(v{1}(1, :), [2 -3]);
d = gainDiagram(2, 'N');
d.variables = struct('N', [1 -1 0.5]);
[v, r] = nflow_blocks_run_diagram(d, 'nb_gainvec_y1');
assert_isequal(r.status, 'done');
assert_isequal(v{1}(1, :), [2 -2 1]);
d = gainDiagram([2 3 4], '2 * N');
d.variables = struct('N', [1 -1 0.5]);
[v, r] = nflow_blocks_run_diagram(d, 'nb_gainvec_y1');
assert_isequal(r.status, 'done');
assert_isequal(v{1}(1, :), [4 -6 4]);
%=============================================================================
% int64 input: each element of the gain quantized to the signal type.
d = nflow_blocks_block_diagram({blk('c', 'Constant', 0, 1, struct('Value', [2 3], 'OutDataType', 'int64')), ...
    blk('g', 'Gain', 1, 1, struct('Gain', [1 -1]))}, {cn('c', 'g', 0, 0)}, 'g', 1, 'nb_gainvec_y');
[v, r] = nflow_blocks_run_diagram(d, 'nb_gainvec_y1');
assert_isequal(r.status, 'done');
assert_isequal(v{1}(1, :), int64([2 -3]));
%=============================================================================
% Complex input: a real vector gain scales both parts of each element.
d = nflow_blocks_block_diagram({blk('re', 'Constant', 0, 1, struct('Value', 2)), ...
    blk('im', 'Constant', 0, 1, struct('Value', 1)), blk('rc', 'RealImagToComplex', 2, 1, struct()), ...
    blk('g', 'Gain', 1, 1, struct('Gain', [1 -1]))}, ...
    {cn('re', 'rc', 0, 0), cn('im', 'rc', 0, 1), cn('rc', 'g', 0, 0)}, 'g', 1, 'nb_gainvec_y');
[v, r] = nflow_blocks_run_diagram(d, 'nb_gainvec_y1');
assert_isequal(r.status, 'done');
assert_isequal(v{1}(1, :), [2+1i, -2-1i]);
%=============================================================================
% Generated code: a ramp through a vector gain (scalar expansion), and a
% vector through a gain given as text; each element split by a Demux.
ramp = blk('r', 'Ramp', 0, 1, struct('slope', 1, 'start', 0));
dScalarIn = nflow_blocks_block_diagram({ramp, blk('g', 'Gain', 1, 1, struct('Gain', [1 -1 3])), ...
    blk('dm', 'Demux', 1, 3, struct('Outputs', 3))}, {cn('r', 'g', 0, 0), cn('g', 'dm', 0, 0)}, ...
    'dm', 3, 'nb_gainvec_c');
dText = nflow_blocks_block_diagram({ramp, blk('k', 'Constant', 0, 1, struct('Value', 2)), ...
    blk('mx', 'Mux', 2, 1, struct('Inputs', 2)), blk('g', 'Gain', 1, 1, struct('Gain', '[2 -0.5]')), ...
    blk('dm', 'Demux', 1, 2, struct('Outputs', 2))}, ...
    {cn('r', 'mx', 0, 0), cn('k', 'mx', 0, 1), cn('mx', 'g', 0, 0), cn('g', 'dm', 0, 0)}, 'dm', 2, 'nb_gainvec_t');
[v, r] = nflow_blocks_run_diagram(dScalarIn, {'nb_gainvec_c1', 'nb_gainvec_c2', 'nb_gainvec_c3'});
assert_isequal(r.status, 'done');
t = (0:10)' * 0.1;
assert_isapprox(v{1}(:), t, 1e-12);
assert_isapprox(v{2}(:), -t, 1e-12);
assert_isapprox(v{3}(:), 3 * t, 1e-12);
[v, r] = nflow_blocks_run_diagram(dText, {'nb_gainvec_t1', 'nb_gainvec_t2'});
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 2 * t, 1e-12);
assert_isapprox(v{2}(:), -ones(11, 1), 1e-12);
for dd = {dScalarIn, dText}
  f = nflow_blocks_write_json(dd{1});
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
end
%=============================================================================
% Generated code reads a gain over an array variable as the simulator does
% (each element of 2 * N on its own copy); it refuses the width mismatch and a
% gain text that resolves to nothing, naming the block and the parameter.
dVar = nflow_blocks_block_diagram({ramp, blk('g', 'Gain', 1, 1, struct('Gain', '2 * N')), ...
    blk('dm', 'Demux', 1, 3, struct('Outputs', 3))}, {cn('r', 'g', 0, 0), cn('g', 'dm', 0, 0)}, ...
    'dm', 3, 'nb_gainvec_v');
dVar.variables = struct('N', [1 -1 0.5]);
[v, r] = nflow_blocks_run_diagram(dVar, {'nb_gainvec_v1', 'nb_gainvec_v2', 'nb_gainvec_v3'});
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 2 * t, 1e-12);
assert_isapprox(v{2}(:), -2 * t, 1e-12);
assert_isapprox(v{3}(:), t, 1e-12);
f = nflow_blocks_write_json(dVar);
[~, fstem] = fileparts(f);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(~isempty(strfind(src, 'out_g__e1 = out_r * -2;')));
rmfile(f);
rmdir([tempdir(), fstem], 's');
dBad = gainDiagram([2 3], [1 -1 4]);
dUnknown = gainDiagram(2, '2 * Q');
dUnknown.variables = struct('N', [1 -1 0.5]);
for dd = {dBad, dUnknown}
  f = nflow_blocks_write_json(dd{1});
  [~, fstem] = fileparts(f);
  for lang = {'C', 'rust'}
    msg = '';
    try
      nflow_codegenerate(f, tempdir(), false, lang{1});
    catch e
      msg = e.message;
    end
    assert_istrue(contains(msg, '''g'''));
    assert_istrue(contains(msg, 'Gain'));
  end
  rmfile(f);
  if isdir([tempdir(), fstem])
    rmdir([tempdir(), fstem], 's');
  end
end
%=============================================================================
addpath(modulepath('nflow_engine', 'tests'));
for lang = {'C', 'rust'}
  if __nflow_codegen_toolchain__(lang{1})
    nflow_codegen_check_numeric(dScalarIn, 'nb_gainvec_num1', lang{1}, {'y1', 'y2', 'y3'}, ...
        {'nb_gainvec_c1', 'nb_gainvec_c2', 'nb_gainvec_c3'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dText, 'nb_gainvec_num2', lang{1}, {'y1', 'y2'}, ...
        {'nb_gainvec_t1', 'nb_gainvec_t2'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dVar, 'nb_gainvec_num3', lang{1}, {'y1', 'y2', 'y3'}, ...
        {'nb_gainvec_v1', 'nb_gainvec_v2', 'nb_gainvec_v3'}, 1e-9, 1e-9);
  end
end
%=============================================================================
