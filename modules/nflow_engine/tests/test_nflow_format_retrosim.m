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
% Retro-simulation contract: the frozen nflow-3 goldens under
% tests/golden_format are read and simulated, and each result is checked
% against the analytic solution of the model. The same model, saved again
% and reloaded, gives exactly the same result.
%=============================================================================
golden_dir = [modulepath('nflow_engine', 'tests'), filesep, 'golden_format'];
bdclose('all');
%=============================================================================
% golden_basic_causal: x' = k*step(t - 1) - x, x(0) = 0.5, k = 2.5 (fixed step).
src = [golden_dir, filesep, 'golden_basic_causal.nflow'];
d = jsondecode(fileread(src));
assert_isequal(d.format, 'nflow-3');
out = sim(src);
t = out.tout;
assert_isequal(t(1), 0);
assert_isapprox(t(end), 5, 1e-12);
y = out.y_golden(:);
ya = 0.5 * exp(-t);
k = t >= 1;
ya(k) = 2.5 + (0.5 * exp(-1) - 2.5) * exp(-(t(k) - 1));
assert_istrue(max(abs(y - ya)) < 1e-2);
assert_isapprox(y(1), 0.5, 1e-12);
%=============================================================================
% golden_solver_varstep: integral of sin(4*pi*t) (Frequency 4*pi rad/s),
% variable-step stiff solver.
src = [golden_dir, filesep, 'golden_solver_varstep.nflow'];
d = jsondecode(fileread(src));
assert_isequal(d.format, 'nflow-3');
out = sim(src);
t = out.tout;
assert_isapprox(t(end), 3, 1e-12);
ya = (1 - cos(4 * pi * t)) / (4 * pi);
assert_istrue(max(abs(out.y_var(:) - ya)) < 1e-4);
%=============================================================================
% golden_subsystem: unit delay of 3 * 2*sin(2*pi*t) (Frequency 2*pi rad/s)
% inside a subsystem, h = 0.1.
src = [golden_dir, filesep, 'golden_subsystem.nflow'];
d = jsondecode(fileread(src));
assert_isequal(d.format, 'nflow-3');
out = sim(src);
t = out.tout;
assert_isequal(numel(t), 21);
ya = [0; 6 * sin(2 * pi * t(1:end - 1))];
assert_isapprox(out.y_sub(:), ya, 1e-10);
%=============================================================================
% golden_acausal: m*s'' + d*s' + k*s = 0, s(0) = 1, v(0) = 0 (DAE solver).
src = [golden_dir, filesep, 'golden_acausal.nflow'];
d = jsondecode(fileread(src));
assert_isequal(d.format, 'nflow-3');
out = sim(src);
t = out.tout;
assert_isapprox(t(end), 10, 1e-12);
wd = sqrt(3.75);
ya = exp(-t / 2) .* (cos(wd * t) + (0.5 / wd) * sin(wd * t));
assert_istrue(max(abs(out.s.signals.values(:) - ya)) < 1e-4);
%=============================================================================
% golden_typed_params: state-space x'' + 2x' + 4x = step(t), read on the scope.
src = [golden_dir, filesep, 'golden_typed_params.nflow'];
d = jsondecode(fileread(src));
assert_isequal(d.format, 'nflow-3');
out = sim(src);
names = {out.logsout.name};
sc = out.logsout(strcmp(names, 'sc'));
assert_isequal(numel(sc), 1);
t = sc.time(:);
assert_isapprox(t(end), 10, 1e-12);
w = sqrt(3);
ya = 0.25 * (1 - exp(-t) .* (cos(w * t) + sin(w * t) / w));
assert_istrue(max(abs(sc.values(:) - ya)) < 1e-2);
assert_isapprox(sc.values(end), 0.25, 1e-3);
%=============================================================================
% nflow-3: the sine Frequency is in rad/s and the Phase in rad.
d = struct();
d.format = 'nflow-3';
d.blocks = {...
  struct('id', 'src', 'type', 'Sin', 'inputs', 0, 'outputs', 1, ...
    'params', struct('Amplitude', 2, 'Frequency', 3, 'Phase', pi / 4)), ...
  struct('id', 'tw', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'nfrs_y', 'SaveFormat', 'Array', ...
      'Decimation', 1, 'MaxDataPoints', 'inf'))};
d.connections = {struct('from', 'src', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0)};
d.sampleTime = 0.01;
d.runtime = 2;
d.variables = 'f = 0.5;';
f = [tempname(), '.nflow'];
fid = fopen(f, 'wt');
fwrite(fid, jsonencode(d));
fclose(fid);
out = sim(f);
assert_isapprox(out.nfrs_y(:), 2 * sin(3 * out.tout(:) + pi / 4), 1e-12);
% An nflow-2 file is no longer read: sim refuses it.
d.format = 'nflow-2';
fid = fopen(f, 'wt');
fwrite(fid, jsonencode(d));
fclose(fid);
id = '';
try
  sim(f);
catch e
  id = e.identifier;
end
assert_isequal(id, 'Nelson:nflow_engine:unsupportedFormatVersion');
rmfile(f);
%=============================================================================
% Every golden saved again simulates exactly like the frozen file. The saved
% copies go to one folder, with the referenced model next to its reference.
files = dir([golden_dir, filesep, '*.nflow']);
assert_isequal(numel(files), 10);
work = [tempname(), '_retrosim'];
mkdir(work);
copyfile([golden_dir, filesep, 'golden_v1_referenced_gain.nflow'], work);
for i = 1:numel(files)
  src = [golden_dir, filesep, files(i).name];
  out2 = sim(src);
  h = load_system(src);
  f = [work, filesep, 'saved_', files(i).name];
  save_system(get_param(h, 'Name'), f);
  bdclose('all');
  d = jsondecode(fileread(f));
  assert_isequal(d.format, 'nflow-3');
  out3 = sim(f);
  assert_istrue(isequal(out2, out3));
  rmfile(f);
end
rmdir(work, 's');
%=============================================================================
