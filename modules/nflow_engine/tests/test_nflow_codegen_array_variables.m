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
% <--WEIGHT 64-->
% <--TIMEOUT 600-->
%=============================================================================
% Code generation reads array variables as the simulator does. A parameter
% naming an array variable (Constant 'N'), an expression of it (Gain '2 * N',
% Constant 'N(2) * 10'), the vector initial condition of a discrete block, a
% mask parameter combined with a model array, the arguments of a model
% reference over the referenced model's own array, and a matrix variable: each
% used to generate 0 (or the scalar width) while the simulation read the
% values. A parameter that does not resolve is now a code generation error
% naming the block and the parameter. The generated C and Rust programs are
% compared with the simulation sample by sample when a toolchain is present.
%=============================================================================
function b = local_block(id, type, nin, nout, params)
  b = struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
end
%=============================================================================
function c = local_conn(from, to, fromIndex, toIndex)
  c = struct('from', from, 'to', to, 'fromIndex', fromIndex, 'toIndex', toIndex);
end
%=============================================================================
function p = local_mask(name, value)
  p = struct('parameters', {{struct('name', name, 'prompt', name, 'type', 'edit', ...
    'evaluate', true, 'tunable', true, 'value', value)}});
end
%=============================================================================
function s = local_gain_spec(gainText)
  % in1 -> Gain(gainText) -> out1
  s = struct();
  s.blocks = {local_block('in1', 'Inport', 0, 1, struct('Port', 1)), ...
    local_block('g', 'Gain', 1, 1, struct('Gain', gainText)), ...
    local_block('out1', 'Outport', 1, 0, struct('Port', 1))};
  s.connections = {local_conn('in1', 'g', 0, 0), local_conn('g', 'out1', 0, 0)};
end
%=============================================================================
function d = local_probe(d, srcId, w, tag)
  % Element k of the w-wide output of srcId to a root Outport named
  % nfav_<tag><k> (the generated CSV column) and to a ToWorkspace variable
  % nfav_r_<tag><k> (the simulator reference).
  dm = ['dm_', tag];
  d.blocks{end + 1} = local_block(dm, 'Demux', 1, w, struct('Outputs', w));
  d.connections{end + 1} = local_conn(srcId, dm, 0, 0);
  for k = 1:w
    name = sprintf('nfav_%s%d', tag, k);
    port = sum(cellfun(@(b) strcmp(b.type, 'Outport'), d.blocks)) + 1;
    d.blocks{end + 1} = local_block(name, 'Outport', 1, 0, struct('Port', port, 'name', name));
    d.blocks{end + 1} = local_block(['tw_', name], 'ToWorkspace', 1, 0, ...
      struct('VariableName', sprintf('nfav_r_%s%d', tag, k), 'SaveFormat', 'Array', ...
      'Decimation', 1, 'MaxDataPoints', 'inf'));
    d.connections{end + 1} = local_conn(dm, name, k - 1, 0);
    d.connections{end + 1} = local_conn(dm, ['tw_', name], k - 1, 0);
  end
end
%=============================================================================
function msg = local_codegen_error(d, lang)
  f = [tempname(), '.nflow'];
  [~, stem] = fileparts(f);
  fid = fopen(f, 'wt');
  fwrite(fid, jsonencode(d));
  fclose(fid);
  msg = '';
  try
    nflow_codegenerate(f, tempdir(), false, lang);
  catch e
    msg = e.message;
  end
  rmfile(f);
  if isdir([tempdir(), stem])
    rmdir([tempdir(), stem], 's');
  end
end
%=============================================================================
function src = local_generate(d, lang)
  f = [tempname(), '.nflow'];
  [~, stem] = fileparts(f);
  fid = fopen(f, 'wt');
  fwrite(fid, jsonencode(d));
  fclose(fid);
  nflow_codegenerate(f, tempdir(), false, lang);
  if strcmp(lang, 'rust')
    src = fileread([tempdir(), stem, '/src/lib.rs']);
  else
    src = fileread([tempdir(), stem, '/model.c']);
  end
  rmfile(f);
  rmdir([tempdir(), stem], 's');
end
%=============================================================================
% The referenced model: u -> Gain 'k * M' -> y, over its own variables.
work = [tempname(), '_nfav'];
mkdir(work);
child = local_gain_spec('k * M');
child.sampleTime = 0.1;
child.duration = 1;
child.variables = struct('k', 1, 'M', [1 2 3]);
fid = fopen([work, '/nfav_child.nflow'], 'wt');
fwrite(fid, jsonencode(child));
fclose(fid);
%=============================================================================
d = struct();
d.blocks = {local_block('r', 'Ramp', 0, 1, struct('slope', 1, 'start', 0)), ...
  local_block('c', 'Constant', 0, 1, struct('Value', 'N')), ...
  local_block('g', 'Gain', 1, 1, struct('Gain', '2 * N')), ...
  local_block('ud', 'UnitDelay', 1, 1, struct('InitialCondition', 'N0')), ...
  local_block('c2', 'Constant', 0, 1, struct('Value', 'N + 1')), ...
  local_block('dl', 'Delay', 1, 1, struct('DelayLength', 2, 'InitialCondition', 'N0 * 2')), ...
  local_block('sm', 'SubSystem', 1, 1, struct('subsystem', local_gain_spec('K * N'), ...
    'mask', local_mask('K', 3))), ...
  local_block('mr', 'ModelReference', 1, 1, struct('ModelName', 'nfav_child', ...
    'ParameterArguments', struct('k', 4))), ...
  local_block('cm', 'Constant', 0, 1, struct('Value', 'A')), ...
  local_block('gs', 'Gain', 1, 1, struct('Gain', 'G')), ...
  local_block('ci', 'Constant', 0, 1, struct('Value', 'N(2) * 10'))};
d.connections = {local_conn('r', 'g', 0, 0), local_conn('c', 'ud', 0, 0), ...
  local_conn('c2', 'dl', 0, 0), local_conn('r', 'sm', 0, 0), local_conn('r', 'mr', 0, 0), ...
  local_conn('r', 'gs', 0, 0)};
d.variables = struct('N', [1 -2 0.5], 'N0', [5 6 7], 'A', [1 2; 3 4], 'G', 0.5);
d.sampleTime = 0.1;
d.duration = 1;
d.baseDir = work;
d = local_probe(d, 'c', 3, 'c');
d = local_probe(d, 'g', 3, 'g');
d = local_probe(d, 'ud', 3, 'u');
d = local_probe(d, 'dl', 3, 'd');
d = local_probe(d, 'sm', 3, 's');
d = local_probe(d, 'mr', 3, 'm');
d = local_probe(d, 'cm', 4, 'a');
d = local_probe(d, 'gs', 1, 't');
d = local_probe(d, 'ci', 1, 'i');
outNames = {};
refVars = {};
for b = d.blocks
  if strcmp(b{1}.type, 'Outport')
    outNames{end + 1} = b{1}.params.name;
    refVars{end + 1} = strrep(b{1}.params.name, 'nfav_', 'nfav_r_');
  end
end
%=============================================================================
% The simulation reads every array.
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
assert_isequal(r.status, 'done');
ref = @(name) evalin('base', name);
t = (0:10)' * 0.1;
N = [1 -2 0.5];
for k = 1:3
  assert_isapprox(ref(sprintf('nfav_r_c%d', k)), N(k) * ones(11, 1), 1e-12);
  assert_isapprox(ref(sprintf('nfav_r_g%d', k)), 2 * N(k) * t, 1e-12);
  assert_isapprox(ref(sprintf('nfav_r_s%d', k)), 3 * N(k) * t, 1e-12);
  assert_isapprox(ref(sprintf('nfav_r_m%d', k)), 4 * k * t, 1e-12);
end
assert_isapprox(ref('nfav_r_u1'), [5; ones(10, 1)], 1e-12);
assert_isapprox(ref('nfav_r_a4'), 4 * ones(11, 1), 1e-12);
assert_isapprox(ref('nfav_r_i1'), -20 * ones(11, 1), 1e-12);
for k = 1:numel(refVars)
  evalin('base', ['clear(''', refVars{k}, ''')']);
end
%=============================================================================
% The generated source carries the values; an array variable is no scalar
% constant of the generated code.
src = local_generate(d, 'C');
assert_istrue(isempty(strfind(src, '#error')));
assert_istrue(~isempty(strfind(src, 'out_c__e1 = -2;')));
assert_istrue(~isempty(strfind(src, 'out_cm__e1 = 2;')));
assert_istrue(~isempty(strfind(src, 'out_cm__e2 = 3;')));
assert_istrue(isempty(strfind(src, 'static const double N ')));
assert_istrue(isempty(strfind(src, 'static const double A ')));
assert_istrue(~isempty(strfind(src, 'out_gs = out_r * 0.5;')));
assert_istrue(~isempty(strfind(src, 'out_ci = -2e+01;')));
srcRust = local_generate(d, 'rust');
assert_istrue(isempty(strfind(srcRust, 'compile_error!')));
assert_istrue(isempty(strfind(srcRust, 'pub const N:')));
%=============================================================================
% A parameter that resolves to nothing stops the generation, naming the block
% and the parameter (at the model level and inside a masked subsystem).
dBad = d;
dBad.blocks{2}.params.Value = 'Q';
dMask = d;
dMask.blocks{7}.params.subsystem = local_gain_spec('K * Q');
for lang = {'C', 'rust'}
  msg = local_codegen_error(dBad, lang{1});
  assert_istrue(contains(msg, 'Value'));
  assert_istrue(contains(msg, '''c'''));
  assert_istrue(contains(msg, '''Q'''));
  msg = local_codegen_error(dMask, lang{1});
  assert_istrue(contains(msg, 'Gain'));
  assert_istrue(contains(msg, '''sm/g'''));
end
% A mask parameter whose value is an array is refused by both.
dArrMask = d;
dArrMask.blocks{7}.params.mask = local_mask('K', [1 2 3]);
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(dArrMask)));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'not a number'));
msg = local_codegen_error(dArrMask, 'C');
assert_istrue(contains(msg, 'not a number'));
%=============================================================================
addpath(modulepath('nflow_engine', 'tests'));
for lang = {'C', 'rust'}
  if nelson.nflow.internal.codegenToolchain(lang{1})
    nflow_codegen_check_numeric(d, 'nfav_num', lang{1}, outNames, refVars, 1e-9, 1e-9);
  end
end
rmdir(work, 's');
%=============================================================================
