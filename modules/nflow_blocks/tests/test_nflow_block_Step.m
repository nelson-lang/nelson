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
% Step: Time, Before, After and SampleTime against the analytic output, C and
% Rust code generation, and the compiled code against the simulator when a
% toolchain is present.
%=============================================================================
[hasC, hasRust] = nelson.nflow.internal.codegenSupport('Step');
assert_istrue(hasC);
assert_istrue(hasRust);
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
t = (0:10)' * 0.1;
%=============================================================================
% Defaults: the unit step at Time.
d = nflow_blocks_block_diagram({blk('s', 'Step', 0, 1, struct('Time', 0.35))}, {}, 's', 1, 'nb_step_y');
[v, r] = nflow_blocks_run_diagram(d, 'nb_step_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), double(t >= 0.35), 1e-12);
%=============================================================================
% Before / After.
d = nflow_blocks_block_diagram({blk('s', 'Step', 0, 1, struct('Time', 0.35, 'Before', -2, 'After', 5))}, {}, 's', 1, 'nb_step_y');
[v, r] = nflow_blocks_run_diagram(d, 'nb_step_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), -2 + 7 * double(t >= 0.35), 1e-12);
%=============================================================================
% A positive SampleTime: the value changes at the first sample hit at or
% after Time (hits every 0.2 s: 0.4 is the first one after 0.3, where the
% continuous step would already have switched).
dSampled = nflow_blocks_block_diagram({blk('s', 'Step', 0, 1, struct('Time', 0.3, 'Before', 1, 'After', 4, 'SampleTime', 0.2))}, {}, 's', 1, 'nb_step_y');
[v, r] = nflow_blocks_run_diagram(dSampled, 'nb_step_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 1 + 3 * double(t >= 0.4 - 1e-9), 1e-12);
%=============================================================================
% SampleTime inf: the value at the start time, held.
d = nflow_blocks_block_diagram({blk('s', 'Step', 0, 1, struct('Time', 0.3, 'Before', 1, 'After', 4, 'SampleTime', Inf))}, {}, 's', 1, 'nb_step_y');
d.blocks{1}.params.SampleTime = 'inf';
[v, r] = nflow_blocks_run_diagram(d, 'nb_step_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), ones(11, 1), 1e-12);
d.blocks{1}.params.Time = 0;
[v, r] = nflow_blocks_run_diagram(d, 'nb_step_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 4 * ones(11, 1), 1e-12);
%=============================================================================
% A variable-step solver stops on the switching instant.
d = nflow_blocks_block_diagram({blk('s', 'Step', 0, 1, struct('Time', 0.35, 'Before', -1, 'After', 2))}, {}, 's', 1, 'nb_step_y');
d.solver = 'ode45';
[v, r] = nflow_blocks_run_diagram(d, 'nb_step_y1');
assert_isequal(r.status, 'done');
assert_isequal(v{1}(1), -1);
assert_isequal(v{1}(end), 2);
%=============================================================================
% Generated code: the default step keeps its historical text.
d = nflow_blocks_block_diagram({blk('s', 'Step', 0, 1, struct('Time', 0.35))}, {}, 's', 1, 'nb_step_y');
f = nflow_blocks_write_json(d);
[~, fstem] = fileparts(f);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(~isempty(strfind(src, '? 1.0 : 0.0)')));
nflow_codegenerate(f, tempdir(), false, 'rust');
src = fileread([tempdir(), fstem, '/src/lib.rs']);
assert_istrue(~isempty(strfind(src, '{ 1.0_f64 } else { 0.0_f64 }')) || ~isempty(strfind(src, '1.0_f64')));
rmfile(f);
if isdir([tempdir(), fstem])
  rmdir([tempdir(), fstem], 's');
end
%=============================================================================
addpath(modulepath('nflow_engine', 'tests'));
for lang = {'C', 'rust'}
  if nelson.nflow.internal.codegenToolchain(lang{1})
    nflow_codegen_check_numeric(dSampled, 'nb_step_num', lang{1}, {'y1'}, {'nb_step_y1'}, 1e-9, 1e-9);
  end
end
%=============================================================================
