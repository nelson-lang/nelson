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
% <--SEQUENTIAL TEST REQUIRED-->
% <--C CPP COMPILER REQUIRED-->
%=============================================================================
% Cross-validation with OMSimulator and FMPy (see tests/crossvalidation/
% README.md). The packages exported by NFlow.ssp.export, in SSP 1.0 and 2.0,
% are validated and read by both tools and simulated by them; the
% trajectories match the NFlow ones at the output points.
% Runs when an environment variable names the Python of the tools:
%   NFLOW_XVAL_PYTHON       a Python with fmpy, numpy, lxml and requests, and
%                           the OMSimulator package (the Python of the platform
%                           of the OMSimulator binaries: x86_64 on Windows)
%   NFLOW_XVAL_OMSIMULATOR  optional: the root of an OMSimulator 3 build
%                           (bin/, lib/) when that Python has no OMSimulator
%                           package
%=============================================================================
py = getenv('NFLOW_XVAL_PYTHON');
oms = getenv('NFLOW_XVAL_OMSIMULATOR');
fmiReady = false;
try
  fmiReady = __nflow_fmi_available__();
catch
end
skip_testsuite(~fmiReady || isempty(py), 'NFLOW_XVAL_PYTHON not set');
kit = [modulepath('nflow_ssp', 'tests'), '/crossvalidation'];
addpath(kit);
root = [tempname(), '_ssp_crossvalidation'];
mkdir(root);
mkdir([root, '/oms']);
% The FMI 2.0 Reference FMUs have no binary for macOS ARM64.
withFmi2 = ~strcmp(computer('arch'), 'maca64');
exported = nflow_xval_export(root, withFmi2);
%=============================================================================
% FMPy: the SSP 1.0 packages validate (FMPy has the 1.0 schemas only), every
% package description is read, and the FMI 2.0 packages simulate.
[st, msg] = system(['"', py, '" -I "', kit, '/xval_fmpy.py" "', root, '"']);
assert_isequal(st, 0, msg);
rep = jsondecode(fileread([root, '/fmpy_report.json']));
names = fieldnames(rep.packages);
% one SSP 1.0 and one SSP 2.0 package per case
assert_isequal(numel(names), 2 * numel(exported));
for k = 1:numel(names)
  e = rep.packages.(names{k});
  if contains(names{k}, 'ssp10')
    assert_isequal(e.validate, 'ok', names{k});
    assert_isequal(e.read, 'ok', names{k});
    assert_isequal(e.version, '1.0');
  end
end
sims = fieldnames(rep.simulations);
for k = 1:numel(sims)
  assert_isequal(rep.simulations.(sims{k}), 'ok', sims{k});
end
%=============================================================================
% The FMI 3.0 SignalConditioning, which no tool simulates as a system: FMPy
% runs its FMI 3.0 FMUs under the master of xval_fmi3.py.
for v = {'ssp10', 'ssp20'}
  [st, msg] = system(['"', py, '" -I "', kit, '/xval_fmi3.py" "', root, '/SignalConditioning_', ...
    v{1}, '.ssp" 3 0.01']);
  assert_isequal(st, 0, msg);
end
%=============================================================================
% OMSimulator: every package conforms to its schema and simulates, except the
% FMI 3.0 SignalConditioning (OMSimulator has no FMI 3.0 Binary variables).
if ~isempty(oms)
  setenv('PYTHONPATH', [oms, '/lib']);
  setenv('PATH', [oms, '/bin', pathsep, getenv('PATH')]);
end
stops = struct('ReferenceFmus', 5, 'ReferenceFmus2', 5, 'SignalConditioning', 3, ...
  'SignalConditioning2', 3, 'GainChain', 10);
cases = exported;
for k = 1:numel(cases)
  for v = {'ssp10', 'ssp20'}
    pkg = [root, '/', cases{k}, '_', v{1}, '.ssp'];
    [st, msg] = system(['"', py, '" -m OMSimulator --validate "', pkg, '"']);
    assert_istrue(st == 0 && contains(msg, 'conforms'), msg);
    if strcmp(cases{k}, 'SignalConditioning')
      continue
    end
    res = [root, '/oms/', cases{k}, '_', v{1}, '.csv'];
    [st, msg] = system(['"', py, '" -m OMSimulator "', pkg, '" --mode cs --stopTime ', ...
      num2str(stops.(cases{k})), ' --stepSize 0.01 --resultFile "', res, '"']);
    assert_istrue(st == 0 && isfile(res), msg);
  end
end
%=============================================================================
% The trajectories match.
[st, msg] = system(['"', py, '" -I "', kit, '/xval_compare.py" "', root, '"']);
assert_isequal(st, 0, msg);
cmp = jsondecode(fileread([root, '/compare.json']));
if ~iscell(cmp)
  cmp = num2cell(cmp);
end
if withFmi2
  assert_isequal(numel(cmp), 12);
else
  assert_isequal(numel(cmp), 6);
end
for k = 1:numel(cmp)
  assert_isfalse(isfield(cmp{k}, 'error'), cmp{k}.case);
  assert_istrue(cmp{k}.maxRel < 1e-9, [cmp{k}.tool, ': ', cmp{k}.case]);
end
rmpath(kit);
%=============================================================================
