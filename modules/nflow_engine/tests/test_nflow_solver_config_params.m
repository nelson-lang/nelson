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
% L11: configuration parameters of the de facto standard through set_param /
% get_param (SolverType, FixedStep, MaxStep, MinStep, InitialStep, RelTol,
% AbsTol, ZeroCrossControl, StartTime, StopTime), set_param(m, 'Solver',
% 'ode23') runs, 'ode15s' runs as BDF with a 'solverSubstituted' warning, and
% code generation refuses the simulation-only solvers explicitly and lowers
% the others (ode2 to ode5, ode8, ode1be, ode23, ode45).
%=============================================================================
bdclose('all');
new_system('slvcfg');
add_block('nflow/continuous/Integrator', 'slvcfg/I', 'InitialCondition', 1);
add_block('nflow/math/Gain', 'slvcfg/G', 'Gain', -1);
add_block('nflow/sink/ToWorkspace', 'slvcfg/Out', 'VariableName', 'ycfg', ...
  'SaveFormat', 'Array');
add_line('slvcfg', 'I/1', 'G/1');
add_line('slvcfg', 'G/1', 'I/1');
add_line('slvcfg', 'I/1', 'Out/1');
set_param('slvcfg', 'StartTime', 0, 'StopTime', 1, 'FixedStep', 0.1);
asserts.isequal(str2double(get_param('slvcfg', 'StopTime')), 1);
asserts.isapprox(str2double(get_param('slvcfg', 'FixedStep')), 0.1, 0, 1e-15);
% FixedStep is the model sample time.
asserts.isapprox(str2double(get_param('slvcfg', 'SampleTime')), 0.1, 0, 1e-15);
%=============================================================================
% Acceptance: set_param(m, 'Solver', 'ode23') runs.
asserts.isequal(get_param('slvcfg', 'SolverType'), 'Fixed-step');
set_param('slvcfg', 'Solver', 'ode23');
asserts.isequal(get_param('slvcfg', 'Solver'), 'ode23');
asserts.isequal(get_param('slvcfg', 'SolverType'), 'Variable-step');
out = sim('slvcfg');
y = out.ycfg(:);
asserts.isequal(numel(y), 11);
asserts.istrue(abs(y(end) - exp(-1)) < 1e-4);
%=============================================================================
% Variable-step parameters are stored as numbers and reach the run.
set_param('slvcfg', 'RelTol', 1e-8, 'AbsTol', 1e-10, 'MaxStep', 0.05, ...
  'MinStep', 1e-6, 'InitialStep', 1e-3);
asserts.isapprox(str2double(get_param('slvcfg', 'MinStep')), 1e-6, 0, 1e-18);
asserts.isapprox(str2double(get_param('slvcfg', 'InitialStep')), 1e-3, 0, 1e-15);
out = sim('slvcfg');
asserts.istrue(abs(out.ycfg(end) - exp(-1)) < 1e-7);
asserts.checkerror('set_param(''slvcfg'', ''MinStep'', -1)', ...
  _('Model parameter ''MinStep'' must be greater than or equal to 0.'));
%=============================================================================
% ZeroCrossControl: 'UseLocalSettings' by default, checked when set.
asserts.isequal(get_param('slvcfg', 'ZeroCrossControl'), 'UseLocalSettings');
set_param('slvcfg', 'ZeroCrossControl', 'DisableAll');
asserts.isequal(get_param('slvcfg', 'ZeroCrossControl'), 'DisableAll');
out = sim('slvcfg');
asserts.istrue(abs(out.ycfg(end) - exp(-1)) < 1e-6);
set_param('slvcfg', 'ZeroCrossControl', 'UseLocalSettings');
asserts.checkerror('set_param(''slvcfg'', ''ZeroCrossControl'', ''never'')', ...
  _('Model parameter ''ZeroCrossControl'' must be ''UseLocalSettings'', ''EnableAll'' or ''DisableAll''.'));
%=============================================================================
% SolverType is derived from the solver; another type selects that type's
% default solver.
set_param('slvcfg', 'SolverType', 'Variable-step');
asserts.isequal(get_param('slvcfg', 'Solver'), 'ode23'); % already variable-step
set_param('slvcfg', 'SolverType', 'Fixed-step');
asserts.isequal(get_param('slvcfg', 'Solver'), 'auto');
set_param('slvcfg', 'SolverType', 'Variable-step');
asserts.isequal(get_param('slvcfg', 'Solver'), 'ode45');
asserts.checkerror('set_param(''slvcfg'', ''SolverType'', ''Hybrid'')', ...
  _('Model parameter ''SolverType'' must be ''Fixed-step'' or ''Variable-step''.'));
% A de facto standard name keeps its own type (ode8 is fixed-step).
set_param('slvcfg', 'Solver', 'ode8');
asserts.isequal(get_param('slvcfg', 'SolverType'), 'Fixed-step');
%=============================================================================
% An unknown solver is refused by set_param, before any run.
msg = '';
try
  set_param('slvcfg', 'Solver', 'odeUnknown');
catch e
  msg = e.message;
end
asserts.istrue(contains(msg, 'odeUnknown'));
asserts.istrue(contains(msg, 'ode15s'));
%=============================================================================
% Acceptance: ode15s runs as the BDF method of CVODES, with a message.
set_param('slvcfg', 'Solver', 'cvodesBdf', 'MinStep', 0, 'InitialStep', 0);
outBdf = sim('slvcfg');
set_param('slvcfg', 'Solver', 'ode15s');
lastwarn('');
out15s = sim('slvcfg');
[wmsg, wid] = lastwarn();
asserts.isequal(wid, 'Nelson:nflow_engine:solverSubstituted');
asserts.istrue(contains(wmsg, 'ode15s'));
asserts.istrue(contains(wmsg, 'cvodesBdf'));
asserts.isequal(out15s.ycfg, outBdf.ycfg);
% sim's own Solver option goes through the same table.
lastwarn('');
outOpt = sim('slvcfg', 'Solver', 'ode113');
[~, wid] = lastwarn();
asserts.isequal(wid, 'Nelson:nflow_engine:solverSubstituted');
asserts.istrue(abs(outOpt.ycfg(end) - exp(-1)) < 1e-4);
% 'discrete' passed to sim overrides the model solver.
outDisc = sim('slvcfg', 'Solver', 'discrete');
asserts.isequal(numel(outDisc.ycfg), 11);
%=============================================================================
% Code generation: the implicit variable-step ode23s / ode23t / ode23tb have
% no lowering (explicit error), a CVODES substitute keeps the variable-step
% rejection, and ode2 / ode3 / ode5 / ode8 / ode1be / ode23 generate without
% any warning (their own stepper, not a substitute).
model = [tempname(), '.nflow'];
[~, modelstem] = fileparts(model);
for s = {'ode23s', 'ode23t', 'ode23tb'}
  set_param('slvcfg', 'Solver', s{1});
  save_system('slvcfg', model);
  msg = '';
  try
    nflow_codegenerate(model, tempdir(), false, 'C');
  catch e
    msg = e.message;
  end
  asserts.istrue(contains(msg, ['''', s{1}, '''']));
  asserts.istrue(contains(msg, 'no code generation lowering'));
end
set_param('slvcfg', 'Solver', 'ode15s');
save_system('slvcfg', model);
msg = '';
try
  nflow_codegenerate(model, tempdir(), false, 'C');
catch e
  msg = e.message;
end
asserts.istrue(contains(msg, 'variable-step solver ''ode15s'''));
% A generatable model (Integrator -> Scope) under each lowered method.
for s = {'ode2', 'ode3', 'ode5', 'ode8', 'ode1be', 'ode23'}
  json = ['{"version":"1.0.0","format":"nflow-3","name":"SolverLowered",', ...
    '"solver":"', s{1}, '","sampleTime":0.1,"runtime":1.0,"blocks":[', ...
    '{"id":"ig","type":"Integrator","x":100,"y":100,"rotation":0,', ...
    '"inputs":1,"outputs":1,"params":{"InitialCondition":1}},', ...
    '{"id":"sc","type":"Scope","x":300,"y":100,"rotation":0,"params":{}}],', ...
    '"connections":[{"from":"ig","fromPort":0,"to":"sc","toPort":0}]}'];
  fid = fopen(model, 'wt');
  fwrite(fid, json);
  fclose(fid);
  lastwarn('');
  nflow_codegenerate(model, tempdir(), false, 'C');
  [~, wid] = lastwarn();
  asserts.isequal(wid, '');
  asserts.istrue(isfile([tempdir(), modelstem, filesep, 'model.c']));
end
rmfile(model);
%=============================================================================
bdclose('all');
evalin('base', 'clear(''ycfg'')');
%=============================================================================
