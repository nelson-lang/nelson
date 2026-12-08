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
% Regression: a Function name Math does not implement fell through to an
% identity fallback, so the block became a plain wire and answered with its own
% input - a wrong result with nothing to see. A name that is not one of the
% Math functions of the de facto standard is refused before the run.
%=============================================================================
doc = struct();
doc.version = '1.0.0';
doc.format = 'nflow-3';
doc.name = 'mathfunction_unknown';
doc.runtime = 0.05;
doc.sampleTime = 0.01;
doc.blocks = {...
  struct('id', 'c', 'type', 'Constant', 'x', 40, 'y', 100, 'rotation', 0, ...
    'params', struct('Value', 3)), ...
  struct('id', 'f', 'type', 'Math', 'x', 240, 'y', 100, 'rotation', 0, ...
    'params', struct('Function', 'no_such_function')), ...
  struct('id', 'tw', 'type', 'ToWorkspace', 'x', 440, 'y', 100, 'rotation', 0, ...
    'params', struct('VariableName', 'y_mf', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'))};
doc.connections = {...
  struct('from', 'c', 'to', 'f', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'f', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0)};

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
asserts.istrue(~isempty(strfind(msg, '(Math)')));
asserts.istrue(~isempty(strfind(msg, 'no_such_function')));
rmfile(model);
%=============================================================================
% 'magnitude^2' is a Math function of the standard; on a real signal it
% squares its input rather than passing it through.
doc.blocks{2}.params.Function = 'magnitude^2';
model2 = [tempname(), '.nflow'];
fid = fopen(model2, 'wt');
fwrite(fid, jsonencode(doc));
fclose(fid);
out = sim(model2);
asserts.isapprox(out.y_mf(end), 9, 0, 1e-9);
rmfile(model2);
%=============================================================================
% The names the block does implement keep working, single and two input.
doc.blocks{2}.params.Function = 'reciprocal';
model3 = [tempname(), '.nflow'];
fid = fopen(model3, 'wt');
fwrite(fid, jsonencode(doc));
fclose(fid);
out3 = sim(model3);
asserts.isapprox(out3.y_mf(end), 1 / 3, 1e-9, 1e-9);
rmfile(model3);
%=============================================================================
