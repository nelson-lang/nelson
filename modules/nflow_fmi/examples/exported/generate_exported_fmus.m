%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Rebuild the exported FMUs and their NFlow reference results.
root = fileparts(nfilename('fullpathext'));

% Gain: the input is a sine of amplitude 1. The reference is NFlow driving the
% exported FMU, so the output follows the input with one step of delay.
folder = [root, '/Gain'];
NFlow.exportfmu([folder, '/Gain.nflow'], folder);
m = jsondecode(fileread([folder, '/Gain.nflow']));
m.blocks = {struct('id', 'in', 'type', 'Sin', 'inputs', 0, 'outputs', 1, ...
  'params', struct('Amplitude', 1, 'Frequency', 1, 'Phase', 0, 'Bias', 0)), ...
  struct('id', 'g', 'type', 'fmu', 'inputs', 1, 'outputs', 1, ...
  'params', struct('path', [folder, '/Gain.fmu']))};
m.connections = {struct('from', 'in', 'to', 'g', 'fromIndex', 0, 'toIndex', 0)};
out = simulateLogged(m, {'g'}, {'y'});
t = out.tout(:);
y = out.y(:);
writeCsv([folder, '/Gain_in.csv'], {'time', 'u'}, [t, sin(t)]);
writeCsv([folder, '/Gain_ref.csv'], {'time', 'y'}, [t, y]);

% Oscillator: no input.
folder = [root, '/Oscillator'];
NFlow.exportfmu([folder, '/Oscillator.nflow'], folder);
m = jsondecode(fileread([folder, '/Oscillator.nflow']));
out = simulateLogged(m, {'ix', 'iv'}, {'x', 'v'});
writeCsv([folder, '/Oscillator_ref.csv'], {'time', 'x', 'v'}, [out.tout(:), out.x(:), out.v(:)]);

% Simulate the model with one ToWorkspace block on each logged signal.
function out = simulateLogged(m, sources, names)
  blocks = m.blocks;
  if ~iscell(blocks)
    blocks = num2cell(blocks);
  end
  connections = m.connections;
  if ~iscell(connections)
    connections = num2cell(connections);
  end
  for k = 1:numel(names)
    id = ['log', int2str(k)];
    blocks{end + 1} = struct('id', id, 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
      'params', struct('VariableName', names{k}, 'SaveFormat', 'Array', 'Decimation', 1, 'MaxDataPoints', 'inf'));
    connections{end + 1} = struct('from', sources{k}, 'to', id, 'fromIndex', 0, 'toIndex', 0);
  end
  m.blocks = blocks;
  m.connections = connections;
  file = [tempname(), '.nflow'];
  filewrite(file, jsonencode(m));
  out = sim(file);
  delete(file);
end

function writeCsv(file, names, values)
  fid = fopen(file, 'wt');
  fprintf(fid, '%s\n', strjoin(strcat('"', names, '"'), ','));
  fprintf(fid, [repmat('%.17g,', 1, numel(names) - 1), '%.17g\n'], values');
  fclose(fid);
end
