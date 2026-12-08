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
% The comparison blocks take the operators of the de facto standard only: '==',
% '~=', '<', '<=', '>=', '>'. A historic spelling (ge, gt, le, lt, eq, ne, !=)
% is refused before the run with an error that names the operator to use; it
% used to be accepted, and an unknown spelling silently fell back to '>='.
%=============================================================================
cases = {...
  {'~=', 1, 1, 0}, {'~=', 1, 2, 1}, {'==', 1, 1, 1}, {'==', 1, 2, 0}, ...
  {'>=', 1, 2, 0}, {'>=', 2, 2, 1}, {'>', 2, 2, 0}, {'>', 3, 2, 1}, ...
  {'<', 1, 2, 1}, {'<', 2, 2, 0}, {'<=', 2, 2, 1}, {'<=', 3, 2, 0}};

for k = 1:numel(cases)
  op = cases{k}{1};
  a = cases{k}{2};
  b = cases{k}{3};
  expected = cases{k}{4};

  doc = struct();
  doc.version = '1.0.0';
  doc.format = 'nflow-3';
  doc.name = 'relop_spelling';
  doc.runtime = 0.05;
  doc.sampleTime = 0.01;
  doc.blocks = {...
    struct('id', 'a', 'type', 'Constant', 'x', 40, 'y', 100, 'rotation', 0, ...
      'params', struct('Value', a)), ...
    struct('id', 'b', 'type', 'Constant', 'x', 40, 'y', 220, 'rotation', 0, ...
      'params', struct('Value', b)), ...
    struct('id', 'r', 'type', 'RelationalOperator', 'x', 240, 'y', 160, ...
      'rotation', 0, 'params', struct('Operator', op)), ...
    struct('id', 'tw', 'type', 'ToWorkspace', 'x', 440, 'y', 160, 'rotation', 0, ...
      'params', struct('VariableName', 'y_relop', 'SaveFormat', 'Array', ...
      'Decimation', 1, 'MaxDataPoints', 'inf'))};
  doc.connections = {...
    struct('from', 'a', 'to', 'r', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'b', 'to', 'r', 'fromIndex', 0, 'toIndex', 1), ...
    struct('from', 'r', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0)};

  model = [tempname(), '.nflow'];
  fid = fopen(model, 'wt');
  fwrite(fid, jsonencode(doc));
  fclose(fid);
  out = sim(model);
  asserts.isequal(out.y_relop(end), expected);
  rmfile(model);
end
%=============================================================================
historic = {'ge', '>='; 'gt', '>'; 'le', '<='; 'lt', '<'; 'eq', '=='; 'ne', '~='; '!=', '~='};
for k = 1:size(historic, 1)
  doc.blocks{3}.params.Operator = historic{k, 1};
  model = [tempname(), '.nflow'];
  fid = fopen(model, 'wt');
  fwrite(fid, jsonencode(doc));
  fclose(fid);
  msg = '';
  try
    sim(model);
  catch e
    msg = e.message;
  end
  rmfile(model);
  asserts.istrue(~isempty(strfind(msg, '(RelationalOperator)')));
  asserts.istrue(~isempty(strfind(msg, ['use ''', historic{k, 2}, ''''])));
end
%=============================================================================
