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
% Regression: the spacer '|' of a Sum or Product 'Inputs' list ("|+-", "*|/")
% was read as an operator, which shifted the signs of the next ports; an
% unknown trigonometric function quietly fell back to sin. The spacer is now
% skipped and an unknown function is an error that names the block.
%=============================================================================
function [y, msg] = local_run(type, params, nIn)
  d = struct();
  d.version = '1.0.0';
  d.format = 'nflow-3';
  d.name = 'operator_lists';
  d.runtime = 0.1;
  d.sampleTime = 0.1;
  values = [6, 3];
  blocks = {};
  conns = {};
  for k = 1:nIn
    id = sprintf('c%d', k);
    blocks{end + 1} = struct('id', id, 'type', 'Constant', 'x', 40, 'y', 60 * k, ...
      'rotation', 0, 'params', struct('Value', values(k)));
    conns{end + 1} = struct('from', id, 'to', 'op', 'fromIndex', 0, 'toIndex', k - 1);
  end
  blocks{end + 1} = struct('id', 'op', 'type', type, 'x', 200, 'y', 100, 'rotation', 0, ...
    'params', params);
  blocks{end + 1} = struct('id', 'tw', 'type', 'ToWorkspace', 'x', 360, 'y', 100, ...
    'rotation', 0, 'params', struct('VariableName', 'y_ops', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'));
  conns{end + 1} = struct('from', 'op', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0);
  d.blocks = blocks;
  d.connections = conns;
  f = [tempname(), '.nflow'];
  fid = fopen(f, 'wt');
  fwrite(fid, jsonencode(d));
  fclose(fid);
  y = [];
  msg = '';
  try
    out = sim(f);
    y = out.y_ops(end);
  catch e
    msg = e.message;
  end
  rmfile(f);
  evalin('base', 'clear(''y_ops'')');
end
%=============================================================================
% Sum: the leading spacer does not shift the signs (6 - 3, not 6 + 3).
y = local_run('Sum', struct('Inputs', '|+-'), 2);
assert_isequal(y, 3);
y = local_run('Sum', struct('Inputs', '+|-'), 2);
assert_isequal(y, 3);
y = local_run('Sum', struct('Inputs', '+-'), 2);
assert_isequal(y, 3);
%=============================================================================
% Product: likewise (6 / 3).
y = local_run('Product', struct('Inputs', '|*/'), 2);
assert_isequal(y, 2);
y = local_run('Product', struct('Inputs', '*|/'), 2);
assert_isequal(y, 2);
%=============================================================================
% Trigonometry: a known function runs, an unknown one is an error.
[y, msg] = local_run('Trigonometry', struct('Function', 'cos'), 1);
assert_isequal(msg, '');
assert_istrue(abs(y - cos(6)) < 1e-12);
[y, msg] = local_run('Trigonometry', struct('Function', 'no_such_fn'), 1);
assert_istrue(isempty(y));
assert_istrue(~isempty(strfind(msg, 'unknown trigonometric function ''no_such_fn''')));
%=============================================================================
