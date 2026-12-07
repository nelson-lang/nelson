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
% sim() forwards the model's / call's Solver (and tolerances) to the engine.
% Previously sim() always ran the default fixed-step engine, ignoring Solver.
%=============================================================================
examples_dir = [modulepath('nflow_blocks'), '/examples'];
model = [examples_dir, '/workspace/To_Workspace_Demo.nflow'];

% Default (no solver) keeps the fixed-step path and runs fine.
out = sim(model);
asserts.istrue(isstruct(out));
asserts.istrue(isfield(out, 'tout'));

% A continuous solver is forwarded. This model has no continuous state: a
% variable-step solver still runs it (the solver integrates a placeholder
% state) and gives the samples of the fixed-step loop.
out3 = sim(model, 'Solver', 'ode45');
asserts.isequal(out3.tout(:), out.tout(:));
asserts.isequal(out3.simout.signals.values(:), out.simout.signals.values(:));
% An unknown solver name reaches the engine, which names it: the Solver option
% is not silently dropped.
msg = '';
try
  sim(model, 'Solver', 'odeUnknown');
catch e
  msg = e.message;
end
asserts.istrue(~isempty(strfind(msg, 'odeUnknown')));

% 'discrete' is treated as no solver (keeps the fixed-step path) and runs fine.
out2 = sim(model, 'Solver', 'discrete');
asserts.istrue(isstruct(out2));

% A malformed Solver value is rejected at the argument level.
bad = '';
try
  sim(model, 'Solver', 42);
catch e
  bad = e.identifier;
end
asserts.isequal(bad, 'Nelson:nflow_engine:simArgs:solverAString');
%=============================================================================
