%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% expression block (renamed from userFunc, now simulates too): evaluates a
% restricted math expression of u at every step.
%=============================================================================
% u + u
r = run_expr('u + u', 3);
asserts.isequal(r.status, 'done');
asserts.isapprox(expr_last_scalar(r), 6, 0, 1e-10);
%=============================================================================
% pow via ^ (interpreter semantics preserved).
r = run_expr('u^2', 5);
asserts.isequal(r.status, 'done');
asserts.isapprox(expr_last_scalar(r), 25, 0, 1e-10);
%=============================================================================
% math function
r = run_expr('sqrt(u)', 9);
asserts.isequal(r.status, 'done');
asserts.isapprox(expr_last_scalar(r), 3, 0, 1e-10);
%=============================================================================
% Array variables keep their shape: K(i,j), v(end), linear indexing.
vars = struct('K', [1 2; 3 4], 'v', [5 6 7]);
r = run_expr('K(2,1) * u + v(end)', 2, vars);
asserts.isequal(r.status, 'done');
asserts.isapprox(expr_last_scalar(r), 13, 0, 1e-10);
r = run_expr('K(3) + u', 1, vars);
asserts.isapprox(expr_last_scalar(r), 3, 0, 1e-10);
%=============================================================================
% Comparisons and logical operators give 1 or 0.
r = run_expr('(u > 2) + (u == 3 & u < 4)', 3);
asserts.isapprox(expr_last_scalar(r), 2, 0, 1e-10);
%=============================================================================
% An unknown character is an error, not skipped.
r = run_expr('u # 2', 3);
asserts.isequal(r.status, 'error');
%=============================================================================
function r = run_expr(expr, constValue, vars)
  if nargin < 3
    vars = struct();
  end
  d = struct();
  d.blocks = {struct('id', 'c', 'type', 'Constant', 'inputs', 0, 'outputs', 1, ...
      'params', struct('Value', constValue)), ...
    struct('id', 'e', 'type', 'Fcn', 'inputs', 1, 'outputs', 1, ...
      'params', struct('Expr', expr)), ...
    struct('id', 'sc', 'type', 'Scope', 'inputs', 1, 'outputs', 0, 'params', struct())};
  d.connections = {struct('from', 'c', 'to', 'e', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'e', 'to', 'sc', 'fromIndex', 0, 'toIndex', 0)};
  d.sampleTime = 0.1; d.duration = 0.2; d.variables = vars;
  r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
end
%=============================================================================
function v = expr_last_scalar(r)
  y = r.scopes(1).series; if iscell(y), y = y{1}; else, y = y(1, :); end
  v = y(end);
end
%=============================================================================
