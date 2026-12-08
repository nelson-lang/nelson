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
% Regression: sim() kept only the literal assignments of the model variables,
% so 'K = 2*pi' was lost while the editor evaluated it. The lines are now
% evaluated in order, as the editor does: each sees the names defined above
% it, '#' starts a comment line, and a line that does not evaluate to a finite
% scalar is skipped.
%=============================================================================
function y = local_run(variablesText, valueExpr)
  d = struct();
  d.version = '1.0.0';
  d.format = 'nflow-3';
  d.name = 'sim_variables_order';
  d.runtime = 0.1;
  d.sampleTime = 0.1;
  d.variables = variablesText;
  d.blocks = {...
    struct('id', 'k', 'type', 'Constant', 'x', 40, 'y', 100, 'rotation', 0, ...
      'params', struct('Value', valueExpr)), ...
    struct('id', 'tw', 'type', 'ToWorkspace', 'x', 240, 'y', 100, 'rotation', 0, ...
      'params', struct('VariableName', 'y_vars', 'SaveFormat', 'Array', ...
      'Decimation', 1, 'MaxDataPoints', 'inf'))};
  d.connections = {struct('from', 'k', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0)};
  f = [tempname(), '.nflow'];
  fid = fopen(f, 'wt');
  fwrite(fid, jsonencode(d));
  fclose(fid);
  out = sim(f);
  rmfile(f);
  y = out.y_vars(end);
  evalin('base', 'clear(''y_vars'')');
end
%=============================================================================
nl = char(10);
% An expression over pi and an earlier name.
txt = ['a = 2', nl, 'K = 2*pi*a', nl, '# a comment line', nl, 'b = K + 1'];
y = local_run(txt, 'b');
assert_istrue(abs(y - (4 * pi + 1)) < 1e-12);
% e is defined, as in the editor.
y = local_run('c = e^2', 'c');
assert_istrue(abs(y - exp(2)) < 1e-12);
% A later line overrides an earlier one; a line that does not evaluate is
% skipped.
txt = ['g = 3', nl, 'g = g * 2', nl, 'h = no_such_name + 1', nl, 'h = 5'];
assert_isequal(local_run(txt, 'g'), 6);
assert_isequal(local_run(txt, 'h'), 5);
% Windows line ends.
y = local_run(['p = 1', char(13), nl, 'q = p + 1'], 'q');
assert_isequal(y, 2);
%=============================================================================
