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
% The model StartTime (nflow-3 "startTime"): the run covers
% [StartTime, StopTime], the time vector and every block see absolute time.
%=============================================================================
d = struct();
d.format = 'nflow-3';
d.blocks = {...
  struct('id', 'clk', 'type', 'Clock', 'inputs', 0, 'outputs', 1, 'params', struct()), ...
  struct('id', 'tw', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'nfst_y', 'SaveFormat', 'Array', ...
      'Decimation', 1, 'MaxDataPoints', 'inf'))};
d.connections = {struct('from', 'clk', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0)};
d.sampleTime = 0.25;
d.startTime = 2;
d.runtime = 5;
d.variables = '';
%=============================================================================
f = [tempname(), '.nflow'];
fid = fopen(f, 'wt');
fwrite(fid, jsonencode(d));
fclose(fid);
out = sim(f);
assert_isequal(out.tout(1), 2);
assert_isequal(out.tout(end), 5);
assert_isequal(numel(out.tout), 13);
assert_isequal(out.nfst_y(:), out.tout(:));
%=============================================================================
% Option override.
out = sim(f, 'StartTime', 1, 'StopTime', 4);
assert_isequal(out.tout(1), 1);
assert_isequal(out.tout(end), 4);
%=============================================================================
% Variable-step solver: same absolute time base. The integrator of the
% clock gives (t^2 - StartTime^2) / 2, so it checks the solver sees absolute time.
d.solver = 'ode45';
d.blocks{end + 1} = struct('id', 'ig', 'type', 'Integrator', 'inputs', 1, 'outputs', 1, ...
  'params', struct('InitialCondition', 0));
d.blocks{end + 1} = struct('id', 'tw2', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
  'params', struct('VariableName', 'nfst_i', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'));
d.connections{end + 1} = struct('from', 'clk', 'to', 'ig', 'fromIndex', 0, 'toIndex', 0);
d.connections{end + 1} = struct('from', 'ig', 'to', 'tw2', 'fromIndex', 0, 'toIndex', 0);
fid = fopen(f, 'wt');
fwrite(fid, jsonencode(d));
fclose(fid);
out = sim(f);
assert_isequal(out.tout(1), 2);
assert_isapprox(out.tout(end), 5, 1e-12);
assert_isapprox(out.nfst_y(end), 5, 1e-9);
assert_isapprox(out.nfst_i(end), (25 - 4) / 2, 1e-6);
%=============================================================================
% StopTime must be after StartTime.
failed = false;
try
  sim(f, 'StartTime', 6);
catch e
  failed = true;
  assert_isequal(e.identifier, 'Nelson:nflow_engine:simFailed');
  assert_istrue(contains(e.message, 'the stop time must be greater than the start time'));
end
assert_istrue(failed);
%=============================================================================
% Model parameter on a loaded system (a file without startTime starts at 0).
d = rmfield(d, 'solver');
d = rmfield(d, 'startTime');
fid = fopen(f, 'wt');
fwrite(fid, jsonencode(d));
fclose(fid);
h = load_system(f);
assert_isequal(get_param(h, 'StartTime'), '0');
set_param(h, 'StartTime', '1.5');
assert_isequal(get_param(h, 'StartTime'), '1.5');
f2 = [tempname(), '.nflow'];
save_system(h, f2);
close_system(h, 0);
saved = jsondecode(fileread(f2));
assert_isequal(saved.format, 'nflow-3');
assert_isequal(saved.startTime, 1.5);
out = sim(f2);
assert_isequal(out.tout(1), 1.5);
%=============================================================================
