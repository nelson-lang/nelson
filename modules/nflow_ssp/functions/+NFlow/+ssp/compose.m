%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sspPath = compose(sspFile, components, connections)
  % Compose NFlow models into an SSP package.
  %   sspPath = NFlow.ssp.compose(sspFile, components)
  %   sspPath = NFlow.ssp.compose(sspFile, components, connections)
  %
  %   components : struct array with fields
  %       .name   component name
  %       .model  path to a .nflow model, exported to an FMI 3.0 FMU
  %   connections (optional) : struct array with fields
  %       .startElement .startConnector .endElement .endConnector
  %       (connectors are the port names of the models, the names of their
  %       Inport and Outport blocks; an empty
  %       element names a connector of the composition itself)
  %
  %   Each model is exported to an FMU and becomes a component of a
  %   composition diagram, which NFlow.ssp.export writes as an SSP 2.0 package.
  narginchk(2, 3);
  if nargin < 3
    connections = struct('startElement', {}, 'startConnector', {}, 'endElement', {}, 'endConnector', {});
  end
  sspFile = char(sspFile);
  staging = tempname();
  mkdir(staging);
  cleanup = onCleanup(@() rmdir(staging, 's')); %#ok<NASGU>
  blocks = {};
  names = {};
  ins = {};
  outs = {};
  for i = 1:numel(components)
    cname = char(components(i).name);
    compDir = fullfile(staging, sprintf('c%d', i));
    fmu = NFlow.exportfmu(char(components(i).model), compDir);
    target = fullfile(compDir, [cname, '.fmu']);
    if ~strcmp(fmu, target)
      movefile(fmu, target);
    end
    [inNames, outNames] = fmuPortNames(target);
    blocks{end + 1} = struct('id', cname, 'type', 'fmu', 'inputs', numel(inNames), ...
      'outputs', numel(outNames), 'x', 200, 'y', 120 * i, ...
      'params', struct('path', target)); %#ok<AGROW>
    names{end + 1} = cname; %#ok<AGROW>
    ins{end + 1} = inNames; %#ok<AGROW>
    outs{end + 1} = outNames; %#ok<AGROW>
  end
  % Connectors of the composition are Inport and Outport blocks, numbered by
  % Port in the order of their first use.
  wires = {};
  ports = {};
  for i = 1:numel(connections)
    cn = connections(i);
    [fromId, fromIndex, blocks, ports] = endPoint(char(cn.startElement), char(cn.startConnector), ...
      'Inport', names, outs, blocks, ports);
    [toId, toIndex, blocks, ports] = endPoint(char(cn.endElement), char(cn.endConnector), ...
      'Outport', names, ins, blocks, ports);
    if ~isempty(fromId) && ~isempty(toId)
      wires{end + 1} = struct('from', fromId, 'fromIndex', fromIndex, 'to', toId, 'toIndex', toIndex); %#ok<AGROW>
    end
  end
  [~, sysName] = fileparts(sspFile);
  model = struct('version', '1.0.0', 'format', 'nflow-3', 'name', sysName, 'blocks', {blocks}, ...
    'connections', {wires}, 'sampleTime', 0.01, 'runtime', 10, 'solver', 'discrete');
  file = fullfile(staging, [regexprep(sysName, '[^A-Za-z0-9_]', '_'), '.nflow']);
  fid = fopen(file, 'wt');
  fwrite(fid, jsonencode(model));
  fclose(fid);
  NFlow.ssp.export(file, sspFile, 'Name', sysName, 'Embed', false);
  sspPath = sspFile;
end
%=============================================================================
function [inNames, outNames] = fmuPortNames(fmuPath)
  % Ordered input and output variable names of an FMU.
  inNames = {};
  outNames = {};
  j = jsondecode(nelson.nflow.internal.fmiInspectJson(char(fmuPath)));
  if ~isfield(j, 'variables')
    return
  end
  vars = j.variables;
  if ~iscell(vars)
    vars = num2cell(vars);
  end
  for v = 1:numel(vars)
    var = vars{v};
    if strcmp(var.causality, 'input')
      inNames{end + 1} = var.name; %#ok<AGROW>
    elseif strcmp(var.causality, 'output')
      outNames{end + 1} = var.name; %#ok<AGROW>
    end
  end
end
%=============================================================================
function [id, index, blocks, ports] = endPoint(element, connector, portType, names, lists, blocks, ports)
  % Block and port index of one end of a connection.
  id = '';
  index = 0;
  if isempty(element)
    key = [portType, ':', connector];
    if ~any(strcmp(ports, key))
      ports{end + 1} = key;
      number = sum(startsWith(ports, [portType, ':']));
      isOut = strcmp(portType, 'Outport');
      blocks{end + 1} = struct('id', ['port_', portType, '_', connector], 'type', portType, ...
        'inputs', double(isOut), 'outputs', double(~isOut), ...
        'x', 40 + 360 * double(isOut), 'y', 40 * numel(ports), ...
        'params', struct('name', connector, 'Port', number));
    end
    id = ['port_', portType, '_', connector];
    return
  end
  k = find(strcmp(names, element), 1);
  if isempty(k)
    error('Nelson:nflow_ssp:unknownElement', 'Unknown component ''%s'' in a connection.', element);
  end
  j = find(strcmp(lists{k}, connector), 1);
  if isempty(j)
    error('Nelson:nflow_ssp:unknownConnector', 'Component ''%s'' has no connector ''%s''.', ...
      element, connector);
  end
  id = element;
  index = j - 1;
end
%=============================================================================
