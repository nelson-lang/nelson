%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [sspPath, report] = export(model, sspFile, varargin)
  % Export an NFlow model as an SSP 1.0 or 2.0 package (.ssp) or description (.ssd).
  %   NFlow.ssp.export(model, sspFile)
  %   [sspPath, report] = NFlow.ssp.export(model, sspFile, name, value, ...)
  %
  % model is a .nflow file or the name of a loaded model.
  % Options:
  %   'SSPVersion'  '1.0' or '2.0' (default: the version of an imported
  %                 model, else '2.0')
  %   'Tolerant'    false (default): refuse SSP 2.0 content that SSP 1.0
  %                 cannot represent; true: drop it and record it
  %   'Embed'       true (default): a package embeds the model under
  %                 extra/org.nelson.nflow/
  %   'Validate'    true (default): validate the written files
  %   'Name'        name of the root system (default: the model name)
  narginchk(2, 12);
  sspFile = convertStringsToChars(sspFile);
  if ~ischar(sspFile) || isempty(sspFile)
    error('Nelson:nflow_ssp:invalidFilename', 'A file name (character vector or string scalar) expected.');
  end
  [json, modelFile, modelDir, cleanupFile] = readModel(model); %#ok<ASGLU>
  m = jsondecode(json);
  opts = parseOptions(varargin, m, modelFile);
  sspFile = ssp_full_path(sspFile);
  [outDir, stem, ext] = fileparts(sspFile);
  sspFile = fullfile(outDir, [stem, ext]);
  ext = lower(ext);
  if ~any(strcmp(ext, {'.ssp', '.ssd'}))
    error('Nelson:nflow_ssp:unsupportedFile', 'Unsupported file type ''%s'' (expected .ssp or .ssd).', ext);
  end
  stage = tempname();
  mkdir(stage);
  stageCleanup = onCleanup(@() removeDir(stage)); %#ok<NASGU>
  ctx = struct('diags', struct('level', {}, 'code', {}, 'message', {}, 'where', {}), ...
    'stage', stage, 'modelDir', modelDir, 'resources', {cell(0, 2)}, 'pathMap', {cell(0, 2)}, ...
    'resourceNames', {{}}, 'units', {unitDefinitions(m)}, 'usedUnits', {{}}, ...
    'model', m, 'modelFile', modelFile, 'enumNote', false, 'version', opts.version, ...
    'tolerant', opts.tolerant);
  % Variant subsystems: a package whose root is one Variant Subsystem (with
  % its ports) keeps every choice as a variant .ssd; elsewhere the active
  % choice is exported.
  vars = variantVariables(m);
  rootVariant = 0;
  if strcmp(ext, '.ssp')
    rootVariant = rootVariantIndex(m);
  end
  [m, ctx] = resolveVariants(m, vars, rootVariant, ctx, opts.name);
  ctx.model = m;
  variantFiles = {};
  if rootVariant > 0
    [variantFiles, ctx] = exportVariants(m, m.blocks{rootVariant}, vars, opts, ctx);
  else
    % The root system.
    if isNative(m)
      [systemXml, ctx] = exportWholeModel(m, opts.name, ctx);
    else
      [systemXml, ~, ctx] = exportSystem(m, opts.name, opts.name, true, ctx);
    end
    ssdText = documentXml(m, opts, systemXml, ctx);
    writeText(fullfile(stage, 'SystemStructure.ssd'), ssdText);
  end
  for k = 1:size(ctx.resources, 1)
    target = fullfile(stage, strrep(ctx.resources{k, 2}, '/', filesep));
    ensureDir(fileparts(target));
    copyfile(ctx.resources{k, 1}, target);
  end
  copyMetaDataFiles(m, stage, ctx.modelDir);
  % The final file: NFlow.ssp.write converts to the requested version and validates.
  staged = [stage, '.ssp'];
  zip(staged, listEntries(stage), [stage, filesep]);
  zipCleanup = onCleanup(@() removeFile(staged)); %#ok<NASGU>
  s = NFlow.ssp.read(staged);
  args = {'SSPVersion', opts.version, 'Tolerant', opts.tolerant, 'Validate', opts.validate && isempty(variantFiles)};
  if strcmp(ext, '.ssd')
    % The component models go next to the description, at the same paths.
    for k = 1:size(ctx.resources, 1)
      target = fullfile(outDir, strrep(ctx.resources{k, 2}, '/', filesep));
      ensureDir(fileparts(target));
      copyfile(ctx.resources{k, 1}, target);
    end
    ensureDir(outDir);
    writeDiags = NFlow.ssp.write(sspFile, s, args{:});
  else
    writeDiags = NFlow.ssp.write(sspFile, s, args{:});
    if ~isempty(variantFiles)
      writeDiags = appendDiags(writeDiags, writeVariants(sspFile, staged, variantFiles, opts));
    end
    if opts.embed
      ctx = embedModel(sspFile, json, opts, ctx);
    end
  end
  ctx.diags = appendDiags(ctx.diags, writeDiags);
  sspPath = sspFile;
  report = ctx.diags;
  if nargout < 2
    bad = report(ismember({report.level}, {'warning', 'error'}));
    for k = 1:numel(bad)
      fprintf('NFlow.ssp.export %s: %s (%s)\n', bad(k).level, bad(k).message, bad(k).where);
    end
  end
end
%=============================================================================
function [json, modelFile, modelDir, cleanupFile] = readModel(model)
  cleanupFile = [];
  if isstring(model) && isscalar(model)
    model = char(model);
  end
  if ~ischar(model) || isempty(model)
    error('Nelson:nflow_ssp:invalidModel', 'A .nflow file or the name of a loaded model expected.');
  end
  if isfile(model)
    modelFile = ssp_full_path(model);
    json = fileread(modelFile);
  elseif bdIsLoaded(model)
    json = nelson.nflow.internal.modelJson(model);
    modelFile = '';
    try
      modelFile = char(get_param(model, 'FileName'));
    catch
    end
    if isempty(modelFile)
      % An unsaved model: a temporary file stands for it.
      modelFile = [tempname(), '.nflow'];
      writeText(modelFile, json);
      cleanupFile = onCleanup(@() removeFile(modelFile));
    end
  else
    error('Nelson:nflow_ssp:modelNotFound', ...
      'Model ''%s'' is not a loaded system nor an existing .nflow file.', model);
  end
  modelDir = fileparts(modelFile);
end
%=============================================================================
function opts = parseOptions(args, m, modelFile)
  opts = struct('version', '', 'tolerant', false, 'embed', true, 'validate', true, 'name', '');
  if mod(numel(args), 2) ~= 0
    error('Nelson:nflow_ssp:invalidOption', 'Options must be name-value pairs.');
  end
  for k = 1:2:numel(args)
    name = lower(convertStringsToChars(args{k}));
    value = args{k + 1};
    switch name
      case 'sspversion'
        value = convertStringsToChars(value);
        if ~any(strcmp(value, {'1.0', '2.0'}))
          error('Nelson:nflow_ssp:invalidVersion', 'SSPVersion must be ''1.0'' or ''2.0''.');
        end
        opts.version = value;
      case 'tolerant'
        opts.tolerant = logical(value);
      case 'embed'
        opts.embed = logical(value);
      case 'validate'
        opts.validate = logical(value);
      case 'name'
        opts.name = convertStringsToChars(value);
      otherwise
        error('Nelson:nflow_ssp:invalidOption:unknown', 'Unknown option ''%s''.', args{k});
    end
  end
  origin = metadataField(m, 'version', '');
  if isempty(opts.version)
    if any(strcmp(origin, {'1.0', '2.0'}))
      opts.version = origin;
    else
      opts.version = '2.0';
    end
  end
  if isempty(opts.name)
    opts.name = metadataField(m, 'systemName', '');
  end
  if isempty(opts.name) && isfield(m, 'name') && ischar(m.name)
    opts.name = m.name;
  end
  if isempty(opts.name)
    [~, opts.name] = fileparts(modelFile);
  end
end
%=============================================================================
function v = metadataField(m, name, default)
  v = default;
  if isfield(m, 'metadata') && isstruct(m.metadata) && isfield(m.metadata, 'ssp') ...
      && isstruct(m.metadata.ssp) && isfield(m.metadata.ssp, name)
    v = m.metadata.ssp.(name);
  end
end
%=============================================================================
function tf = isNative(m)
  % A model without FMU blocks nor subsystems that carry an SSP structure is
  % exported as one component.
  tf = ~hasStructure(m);
end
%=============================================================================
function tf = hasStructure(d)
  % A diagram holds an SSP structure when it has components (FMUs, placeholders,
  % nested structures) or when it is only made of ports, connections and the
  % blocks that stand for transformations.
  tf = false;
  blocks = asCell(fieldOr(d, 'blocks', {}));
  allPresentation = true;
  for k = 1:numel(blocks)
    b = blocks{k};
    switch b.type
      case {'fmu', 'fmuMe', 'modelica', 'ModelReference'}
        tf = true;
      case 'SubSystem'
        tf = isPlaceholder(b) || hasStructure(innerDiagram(b));
        allPresentation = false;
      otherwise
        allPresentation = allPresentation && isPresentation(b);
    end
    if tf
      return
    end
  end
  tf = allPresentation;
end
%=============================================================================
function [xml, iface, ctx] = exportSystem(d, name, path, isRoot, ctx)
  % One system: the root model or a subsystem that holds an SSP structure.
  blocks = asCell(fieldOr(d, 'blocks', {}));
  conns = asCell(fieldOr(d, 'connections', {}));
  ids = cellfun(@(b) b.id, blocks, 'UniformOutput', false);
  [ports, iface] = systemPorts(d, blocks, isRoot);
  % Elements.
  elems = struct('id', {}, 'name', {}, 'inputs', {}, 'outputs', {}, 'units', {});
  elemXml = '';
  usedNames = {};
  for k = 1:numel(blocks)
    b = blocks{k};
    where = [path, '.', b.id];
    switch b.type
      case {'fmu', 'fmuMe'}
        [ename, usedNames] = uniqueName(b.id, usedNames);
        [x, info, ctx] = fmuComponent(b, ename, where, ctx);
      case 'modelica'
        [ename, usedNames] = uniqueName(b.id, usedNames);
        [x, info, ctx] = modelicaComponent(b, ename, where, ctx);
      case 'ModelReference'
        [ename, usedNames] = uniqueName(subsystemName(b), usedNames);
        [x, info, ctx] = referenceComponent(b, ename, where, ctx);
      case 'SubSystem'
        [ename, usedNames] = uniqueName(subsystemName(b), usedNames);
        inner = innerDiagram(b);
        if isPlaceholder(b)
          [x, info, ctx] = emptyComponent(b, ename, inner, ctx);
        elseif hasStructure(inner)
          [x, innerIface, ctx] = exportSystem(inner, ename, where, false, ctx);
          x = insertGeometry(x, b, 'System');
          info = struct('inputs', {innerIface.inputs}, 'outputs', {innerIface.outputs}, ...
            'units', {innerIface.units});
        else
          [x, info, ctx] = subsystemComponent(b, ename, inner, where, ctx);
        end
      otherwise
        if ~isPresentation(b)
          ctx = addDiag(ctx, 'warning', 'unsupportedBlock', sprintf(['Block ''%s'' of type ''%s'' is ', ...
            'not an FMU nor a subsystem: it is not exported.'], b.id, b.type), where);
        end
        continue
    end
    elemXml = [elemXml, x]; %#ok<AGROW>
    elems(end + 1) = struct('id', b.id, 'name', ename, 'inputs', {info.inputs}, ...
      'outputs', {info.outputs}, 'units', {info.units}); %#ok<AGROW>
  end
  % Connections, traced through the blocks that stand for transformations.
  connXml = '';
  for k = 1:numel(conns)
    c = conns{k};
    src = sourceEnd(c.from, c.fromIndex, blocks, ids, ports, elems);
    if isempty(src)
      continue
    end
    tr = struct('factor', 1, 'offset', 0, 'unit', false, 'mapping', [], 'ok', true);
    [connXml, ctx] = trace(c.to, c.toIndex, src, tr, blocks, ids, conns, ports, elems, connXml, ctx, path, 0);
  end
  % Calculated-parameter links between FMU components: parameter connections.
  for k = 1:numel(blocks)
    b = blocks{k};
    if ~any(strcmp(b.type, {'fmu', 'fmuMe'})) || ~isfield(b.params, 'parameterSources')
      continue
    end
    links = asCell(b.params.parameterSources);
    dstElem = find(strcmp({elems.id}, b.id), 1);
    for j = 1:numel(links)
      l = links{j};
      srcElem = find(strcmp({elems.id}, fieldOr(l, 'block', '')), 1);
      if isempty(srcElem) || isempty(dstElem)
        ctx = addDiag(ctx, 'warning', 'parameterLinkNotExported', sprintf( ...
          'The parameter link to ''%s'' names no exported component: it is not exported.', ...
          fieldOr(l, 'parameter', '')), [path, '.', b.id]);
        continue
      end
      connXml = [connXml, sprintf(['<ssd:Connection startElement="%s" startConnector="%s" ', ...
        'endElement="%s" endConnector="%s"/>\n'], esc(elems(srcElem).name), esc(l.variable), ...
        esc(elems(dstElem).name), esc(l.parameter))]; %#ok<AGROW>
    end
  end
  % Connectors and parameters of the system.
  [connectorsXml, ctx] = portConnectors(ports, ctx);
  [bindingXml, paramXml, ctx] = systemParameters(d, blocks, isRoot, ctx);
  connectorsXml = [connectorsXml, paramXml];
  xml = sprintf('<ssd:System name="%s">\n', esc(name));
  if ~isempty(connectorsXml)
    xml = [xml, '<ssd:Connectors>', newline, connectorsXml, '</ssd:Connectors>', newline];
  end
  xml = [xml, bindingXml];
  if isRoot
    xml = [xml, preservedXml(metadataField(ctx.model, 'systemMetaData', {}))];
  end
  if ~isempty(elemXml)
    xml = [xml, '<ssd:Elements>', newline, elemXml, '</ssd:Elements>', newline];
  end
  if ~isempty(connXml)
    xml = [xml, '<ssd:Connections>', newline, connXml, '</ssd:Connections>', newline];
  end
  xml = [xml, '</ssd:System>', newline];
end
%=============================================================================
function [ports, iface] = systemPorts(d, blocks, isRoot)
  % Inports, Outports and (at the root) the plain To Workspace blocks, which
  % stand for system outputs.
  % The ports of the level are its Inport and Outport blocks, numbered by
  % Port and named by their name parameter (else the block id); Goto and From
  % blocks are signal routing, resolved into connections.
  ports = struct('id', {}, 'name', {}, 'kind', {}, 'type', {}, 'unit', {}, 'dims', {}, 'description', {}, ...
    'order', {});
  for k = 1:numel(blocks)
    b = blocks{k};
    p = fieldOr(b, 'params', struct());
    switch b.type
      case {'Inport', 'Outport'}
        kind = ternary(strcmp(b.type, 'Inport'), 'input', 'output');
        ports(end + 1) = struct('id', b.id, 'name', portName(b), 'kind', kind, ...
          'type', portDataType(p), 'unit', portUnit(p), 'dims', portDimensions(p), ...
          'description', fieldOr(p, 'Description', ''), 'order', portNumber(p)); %#ok<AGROW>
      case 'ToWorkspace'
        if isRoot && isempty(fieldOr(p, 'sspRole', ''))
          name = regexprep(fieldOr(p, 'VariableName', b.id), '[^a-zA-Z0-9_]', '_');
          ports(end + 1) = struct('id', b.id, 'name', name, 'kind', 'output', 'type', 'double', ...
            'unit', '', 'dims', 1, 'description', '', 'order', inf); %#ok<AGROW>
        end
    end
  end
  % Declared order: Inports and Outports by port number, then the others.
  if ~isempty(ports)
    [~, order] = sortrows([double(strcmp({ports.kind}, 'output'))', [ports.order]', (1:numel(ports))']);
    ports = ports(order);
  end
  % A name used twice (an Outport and its logging block) is one connector.
  [~, first] = unique(strcat({ports.kind}, ':', {ports.name}), 'stable');
  keep = false(1, numel(ports));
  keep(first) = true;
  for k = find(~keep)
    j = find(strcmp({ports.name}, ports(k).name) & strcmp({ports.kind}, ports(k).kind), 1);
    ports(j).id = [ports(j).id, '|', ports(k).id];
  end
  ports = ports(keep);
  iface = struct('inputs', {{ports(strcmp({ports.kind}, 'input')).name}}, ...
    'outputs', {{ports(strcmp({ports.kind}, 'output')).name}}, 'units', {cell(0, 2)});
  for k = 1:numel(ports)
    if ~isempty(ports(k).unit)
      iface.units(end + 1, :) = {ports(k).name, ports(k).unit};
    end
  end
end
%=============================================================================
function tag = labelTag(b)
  % The tag that pairs a Goto block with its From blocks.
  p = fieldOr(b, 'params', struct());
  tag = char(fieldOr(p, 'GotoTag', ''));
end
%=============================================================================
function name = portName(b)
  % The name of an Inport or Outport block: its name parameter, else its id.
  p = fieldOr(b, 'params', struct());
  name = char(fieldOr(p, 'name', ''));
  if isempty(name)
    name = char(b.id);
  end
end
%=============================================================================
function n = portNumber(p)
  % The Port parameter of a port block (inf when it has none).
  n = fieldOr(p, 'Port', inf);
  if ischar(n) || isstring(n)
    n = str2double(n);
  end
  if ~isnumeric(n) || ~isscalar(n) || isnan(n)
    n = inf;
  end
  n = double(n);
end
%=============================================================================
function t = portDataType(p)
  % The data type of a port block: DataType (written by the SSP import), else
  % OutDataTypeStr when it names a type, else double.
  t = fieldOr(p, 'DataType', '');
  if isempty(t)
    t = char(fieldOr(p, 'OutDataTypeStr', ''));
    if startsWith(lower(t), 'inherit')
      t = '';
    end
  end
  if isempty(t)
    t = 'double';
  end
end
%=============================================================================
function u = portUnit(p)
  % The unit of a port block ('' when it inherits its unit).
  u = char(fieldOr(p, 'Unit', ''));
  if any(strcmpi(u, {'inherit', 'inherited'}))
    u = '';
  end
end
%=============================================================================
function dims = portDimensions(p)
  % The dimensions of a port block (1 when they are inherited, -1).
  dims = fieldOr(p, 'PortDimensions', 1);
  if isnumeric(dims) && isequal(dims, -1)
    dims = 1;
  elseif (ischar(dims) || isstring(dims)) && strcmp(strtrim(char(dims)), '-1')
    dims = 1;
  end
end
%=============================================================================
function [xml, ctx] = portConnectors(ports, ctx)
  xml = '';
  for k = 1:numel(ports)
    p = ports(k);
    [t, dims, ctx] = portType(p, ctx);
    xml = [xml, sprintf('<ssd:Connector name="%s" kind="%s"%s>%s</ssd:Connector>\n', esc(p.name), p.kind, ...
      optAttr('description', p.description), typeXml(t, p.unit, dims, ctx))]; %#ok<AGROW>
    ctx = useUnit(ctx, t, p.unit);
  end
end
%=============================================================================
function [t, dims, ctx] = portType(p, ctx)
  dims = p.dims;
  if iscell(dims)
    dims = cell2mat(dims);
  end
  if ischar(dims)
    dims = str2num(dims); %#ok<ST2NM>
  end
  switch lower(char(p.type))
    case {'double', 'auto', ''}
      t = 'Float64';
    case 'single'
      t = 'Float32';
    case {'int8', 'int16', 'int32', 'int64'}
      t = ['Int', p.type(4:end)];
    case {'uint8', 'uint16', 'uint32', 'uint64'}
      t = ['UInt', p.type(5:end)];
    case {'boolean', 'logical'}
      t = 'Boolean';
    case 'string'
      t = 'String';
    otherwise
      t = 'Float64';
  end
end
%=============================================================================
function x = typeXml(t, unit, dims, ctx)
  % Connector type of SSP 2.0, with its unit when the unit is defined.
  unitAttr = '';
  if any(strcmp(t, {'Float64', 'Float32'})) && ~isempty(unit) && hasUnit(ctx, unit)
    unitAttr = sprintf(' unit="%s"', esc(unit));
  end
  x = sprintf('<ssc:%s%s/>', t, unitAttr);
  if ~isempty(dims) && isnumeric(dims) && (numel(dims) > 1 || dims(1) > 1)
    for k = 1:numel(dims)
      if dims(k) > 0
        x = [x, sprintf('<ssc:Dimension size="%d"/>', dims(k))]; %#ok<AGROW>
      else
        x = [x, '<ssc:Dimension/>']; %#ok<AGROW>
      end
    end
  end
end
%=============================================================================
function [xml, info, ctx] = fmuComponent(b, ename, where, ctx)
  p = b.params;
  file = resolvePath(fieldOr(p, 'path', ''), ctx.modelDir);
  if isempty(file) || ~isfile(file)
    error('Nelson:nflow_ssp:fmuNotFound', 'FMU of block ''%s'' not found: %s', b.id, fieldOr(p, 'path', ''));
  end
  [~, stem] = fileparts(file);
  stem = fieldOr(p, 'resourceName', stem);
  [rel, ctx] = addResource(file, stem, '.fmu', ctx);
  ctx.pathMap(end + 1, :) = {fieldOr(p, 'path', ''), rel};
  [vars, ctx] = fmuVariables(file, where, ctx);
  impl = ternary(strcmp(b.type, 'fmuMe'), 'ModelExchange', 'CoSimulation');
  if strcmpi(fieldOr(p, 'interfaceType', ''), 'scheduledExecution')
    impl = 'ScheduledExecution';
  end
  inUnits = unitMap(fieldOr(p, 'inputNames', {}), fieldOr(p, 'inputUnits', {}));
  outUnits = unitMap(fieldOr(p, 'outputNames', {}), fieldOr(p, 'outputUnits', {}));
  units = [inUnits; outUnits];
  connectors = '';
  info = struct('inputs', {{}}, 'outputs', {{}}, 'units', {units});
  % A block that names its ports (an imported component declares only the
  % connectors it uses) exports those inputs and outputs only, so that a
  % round trip keeps its interface; parameters and clocks are all kept.
  declaredIn = asCellstr(fieldOr(p, 'inputNames', {}));
  declaredOut = asCellstr(fieldOr(p, 'outputNames', {}));
  % Names that are not all FMU variables (ports renamed) keep every connector.
  if ~all(ismember(declaredIn, {vars(strcmp({vars.kind}, 'input')).name}))
    declaredIn = {};
  end
  if ~all(ismember(declaredOut, {vars(strcmp({vars.kind}, 'output')).name}))
    declaredOut = {};
  end
  for k = 1:numel(vars)
    v = vars(k);
    if ~strcmp(v.type, 'Clock') && ((strcmp(v.kind, 'input') && ~isempty(declaredIn) ...
        && ~any(strcmp(declaredIn, v.name))) || (strcmp(v.kind, 'output') ...
        && ~isempty(declaredOut) && ~any(strcmp(declaredOut, v.name))))
      continue
    end
    unit = '';
    i = find(strcmp(units(:, 1), v.name), 1);
    if ~isempty(i)
      unit = units{i, 2};
    end
    tx = typeXml(v.type, unit, v.dims, ctx);
    if strcmp(v.type, 'Clock')
      tx = v.clockXml;
    end
    connectors = [connectors, sprintf('<ssd:Connector name="%s" kind="%s">%s%s</ssd:Connector>\n', ...
      esc(v.name), v.kind, tx, v.clockRefs)]; %#ok<AGROW>
    ctx = useUnit(ctx, v.type, unit);
    % A periodic input clock is ticked from its interval: no block port.
    periodic = strcmp(v.type, 'Clock') && ~contains(v.clockXml, '"triggered"');
    if strcmp(v.kind, 'input') && ~periodic
      info.inputs{end + 1} = v.name;
    elseif strcmp(v.kind, 'output')
      info.outputs{end + 1} = v.name;
    end
  end
  % The block ports follow its declared names when they differ from the FMU.
  if isfield(p, 'inputNames') && ~isempty(p.inputNames)
    info.inputs = asCellstr(p.inputNames);
  end
  if isfield(p, 'outputNames') && ~isempty(p.outputNames)
    info.outputs = asCellstr(p.outputNames);
  end
  binding = '';
  values = fieldOr(p, 'parameterValues', struct());
  if isstruct(values) && ~isempty(fieldnames(values))
    [ssvRel, ctx] = parameterFile(values, vars, ename, ctx);
    binding = sprintf(['<ssd:ParameterBindings><ssd:ParameterBinding type="application/x-ssp-parameter-set" ', ...
      'source="%s"/></ssd:ParameterBindings>\n'], esc(ssvRel));
  end
  % The communication step of the block, for NFlow.ssp.import.
  annotation = '';
  ts = fieldOr(p, 'SampleTime', -1);
  if isnumeric(ts) && isscalar(ts) && ts > 0
    annotation = sprintf(['<ssd:Annotations><ssc:Annotation type="org.nelson.nflow"><nf:Block ', ...
      'xmlns:nf="urn:org.nelson.nflow:ssp" SampleTime="%s"/></ssc:Annotation></ssd:Annotations>\n'], ...
      ssp_num2str(double(ts)));
  end
  xml = sprintf(['<ssd:Component name="%s" type="application/x-fmu-sharedlibrary" source="%s" ', ...
    'implementation="%s">\n<ssd:Connectors>\n%s</ssd:Connectors>\n%s%s%s</ssd:Component>\n'], ...
    esc(ename), esc(rel), impl, connectors, geometryXml(b), binding, annotation);
end
%=============================================================================
function [xml, info, ctx] = modelicaComponent(b, ename, where, ctx)
  % A modelica block becomes a text/x-modelica component whose source is the
  % Modelica file (or its inline text written to a file).
  p = b.params;
  file = resolvePath(fieldOr(p, 'file', ''), ctx.modelDir);
  if isempty(file) || ~isfile(file)
    src = fieldOr(p, 'source', '');
    if isempty(src)
      error('Nelson:nflow_ssp:modelicaNotFound', 'Modelica model of block ''%s'' not found: %s', ...
        b.id, fieldOr(p, 'file', ''));
    end
    file = fullfile(ctx.stage, '__modelica__', [ename, '.mo']);
    ensureDir(fileparts(file));
    writeText(file, src);
  end
  [~, stem] = fileparts(file);
  model = fieldOr(p, 'modelName', '');
  if isempty(model)
    model = stem;
  end
  [rel, ctx] = addResource(file, stem, '.mo', ctx);
  if ~isempty(fieldOr(p, 'file', ''))
    ctx.pathMap(end + 1, :) = {fieldOr(p, 'file', ''), rel};
  end
  ins = asCellstr(fieldOr(p, 'inputNames', {}));
  outs = asCellstr(fieldOr(p, 'outputNames', {}));
  if numel(ins) ~= double(fieldOr(b, 'inputs', 0)) || numel(outs) ~= double(fieldOr(b, 'outputs', 1))
    ctx = addDiag(ctx, 'warning', 'modelicaPorts', sprintf(['The ports of Modelica block ''%s'' are not ', ...
      'named (inputNames, outputNames): they are exported as declared.'], b.id), where);
  end
  connectors = '';
  for k = 1:numel(ins)
    connectors = [connectors, sprintf('<ssd:Connector name="%s" kind="input"><ssc:Float64/></ssd:Connector>\n', ...
      esc(ins{k}))]; %#ok<AGROW>
  end
  for k = 1:numel(outs)
    connectors = [connectors, sprintf('<ssd:Connector name="%s" kind="output"><ssc:Float64/></ssd:Connector>\n', ...
      esc(outs{k}))]; %#ok<AGROW>
  end
  values = fieldOr(p, 'parameterValues', struct());
  binding = '';
  if isstruct(values) && ~isempty(fieldnames(values))
    names = fieldnames(values);
    items = '';
    for k = 1:numel(names)
      connectors = [connectors, sprintf(['<ssd:Connector name="%s" kind="parameter"><ssc:Float64/>', ...
        '</ssd:Connector>\n'], esc(names{k}))]; %#ok<AGROW>
      items = [items, sprintf('<ssv:Parameter name="%s"><ssv:Float64 value="%s"/></ssv:Parameter>\n', ...
        esc(names{k}), ssp_num2str(double(values.(names{k}))))]; %#ok<AGROW>
    end
    binding = sprintf(['<ssd:ParameterBindings><ssd:ParameterBinding><ssd:ParameterValues>\n', ...
      '<ssv:ParameterSet version="2.0" name="%s">\n<ssv:Parameters>\n%s</ssv:Parameters>\n</ssv:ParameterSet>\n', ...
      '</ssd:ParameterValues></ssd:ParameterBinding></ssd:ParameterBindings>\n'], esc(ename), items);
  end
  xml = sprintf('<ssd:Component name="%s" type="text/x-modelica; path=%s" source="%s">\n', ...
    esc(ename), esc(model), esc(rel));
  if ~isempty(connectors)
    xml = [xml, '<ssd:Connectors>', newline, connectors, '</ssd:Connectors>', newline];
  end
  xml = [xml, geometryXml(b), binding, '</ssd:Component>', newline];
  info = struct('inputs', {ins}, 'outputs', {outs}, 'units', {cell(0, 2)});
end
%=============================================================================
function [xml, info, ctx] = referenceComponent(b, ename, where, ctx)
  % A Model Reference block: the referenced model is exported as its own
  % package, used as an application/x-ssp-package component; its model
  % arguments are the parameter binding of the component.
  p = b.params;
  name = fieldOr(p, 'ModelName', '');
  [~, ~, e] = fileparts(name);
  if isempty(e)
    name = [name, '.nflow'];
  end
  file = resolvePath(name, ctx.modelDir);
  if isempty(file) || ~isfile(file)
    error('Nelson:nflow_ssp:modelNotFound:reference', 'Model referenced by block ''%s'' not found: %s', b.id, name);
  end
  [~, stem] = fileparts(file);
  nested = [tempname(), '_', stem, '.ssp'];
  [~, sub] = NFlow.ssp.export(file, nested, 'SSPVersion', ctx.version, 'Tolerant', ctx.tolerant, 'Validate', false);
  for k = 1:numel(sub)
    ctx = addDiag(ctx, sub(k).level, sub(k).code, sub(k).message, [where, ': ', sub(k).where]);
  end
  [rel, ctx] = addResource(nested, stem, '.ssp', ctx);
  ref = jsondecode(fileread(file));
  info = struct('inputs', {{}}, 'outputs', {{}}, 'units', {cell(0, 2)});
  connectors = '';
  blocks = asCell(fieldOr(ref, 'blocks', {}));
  for k = 1:numel(blocks)
    rb = blocks{k};
    rp = fieldOr(rb, 'params', struct());
    if ~any(strcmp(rb.type, {'Inport', 'Outport'}))
      continue
    end
    pname = portName(rb);
    kind = ternary(strcmp(rb.type, 'Inport'), 'input', 'output');
    connectors = [connectors, sprintf('<ssd:Connector name="%s" kind="%s">%s</ssd:Connector>\n', ...
      esc(pname), kind, typeXml('Float64', '', [], ctx))]; %#ok<AGROW>
    if strcmp(kind, 'input')
      info.inputs{end + 1} = pname;
    else
      info.outputs{end + 1} = pname;
    end
  end
  binding = '';
  values = fieldOr(p, 'ParameterArguments', struct());
  if isstruct(values) && ~isempty(fieldnames(values))
    [ssvRel, ctx] = parameterFile(values, struct('name', {}, 'type', {}), ename, ctx);
    binding = sprintf(['<ssd:ParameterBindings><ssd:ParameterBinding type="application/x-ssp-parameter-set" ', ...
      'source="%s"/></ssd:ParameterBindings>\n'], esc(ssvRel));
  end
  xml = sprintf(['<ssd:Component name="%s" type="application/x-ssp-package" source="%s">\n', ...
    '<ssd:Connectors>\n%s</ssd:Connectors>\n%s%s</ssd:Component>\n'], esc(ename), esc(rel), connectors, ...
    geometryXml(b), binding);
end
%=============================================================================
function vars = variantVariables(m)
  % Numeric model variables and typed parameters, for variant conditions.
  vars = struct();
  v = fieldOr(m, 'variables', struct());
  if isstruct(v)
    f = fieldnames(v);
    for k = 1:numel(f)
      x = v.(f{k});
      if (isnumeric(x) || islogical(x)) && isscalar(x)
        vars.(f{k}) = double(x);
      end
    end
  end
  prm = asCell(fieldOr(m, 'parameters', {}));
  for k = 1:numel(prm)
    q = prm{k};
    if isstruct(q) && isfield(q, 'name') && isfield(q, 'value') && isnumeric(q.value) && isscalar(q.value)
      vars.(q.name) = double(q.value);
    end
  end
end
%=============================================================================
function idx = activeChoice(b, vars, where)
  % Index of the active choice of a Variant Subsystem block.
  p = b.params;
  choices = asCell(fieldOr(p, 'Variants', {}));
  label = strtrim(fieldOr(p, 'LabelModeActiveChoice', ''));
  idx = 0;
  if ~isempty(label)
    idx = find(cellfun(@(c) strcmp(fieldOr(c, 'name', ''), label), choices), 1);
    if isempty(idx)
      error('Nelson:nflow_ssp:noActiveVariant', '%s: no variant choice named ''%s''.', where, label);
    end
    return
  end
  fallback = 0;
  text = jsonencode(vars);
  for k = 1:numel(choices)
    cond = strtrim(fieldOr(choices{k}, 'condition', ''));
    if strcmp(cond, '(default)')
      fallback = k;
    elseif ~isempty(cond)
      [tf, msg] = nelson.nflow.internal.variantCondition(cond, text);
      if ~isempty(msg)
        error('Nelson:nflow_ssp:invalidVariantCondition', '%s: invalid condition ''%s'' (%s).', where, cond, msg);
      end
      if tf
        idx = k;
        return
      end
    end
  end
  idx = fallback;
  if idx == 0
    error('Nelson:nflow_ssp:noActiveVariant:noDefault', ...
      '%s: no variant condition holds and there is no (default) choice.', where);
  end
end
%=============================================================================
function idx = rootVariantIndex(m)
  % The root is one Variant Subsystem with its ports and output logging.
  idx = 0;
  blocks = asCell(fieldOr(m, 'blocks', {}));
  for k = 1:numel(blocks)
    b = blocks{k};
    if strcmp(b.type, 'variantSubsystem')
      if idx > 0
        idx = 0;
        return
      end
      idx = k;
    elseif ~any(strcmp(b.type, {'Inport', 'Outport', 'From', 'Goto', 'ToWorkspace', 'comment'}))
      idx = 0;
      return
    end
  end
end
%=============================================================================
function [d, ctx] = resolveVariants(d, vars, keep, ctx, path)
  % Variant Subsystem blocks become subsystems of their active choice, at
  % every level; block `keep` of this level keeps its choices (each resolved).
  if ~isfield(d, 'blocks')
    return
  end
  blocks = asCell(d.blocks);
  for k = 1:numel(blocks)
    b = blocks{k};
    where = [path, '.', b.id];
    if strcmp(b.type, 'variantSubsystem')
      choices = asCell(fieldOr(b.params, 'Variants', {}));
      if k == keep
        for j = 1:numel(choices)
          [choices{j}.subsystem, ctx] = resolveVariants(choices{j}.subsystem, vars, 0, ctx, where);
        end
        b.params.Variants = choices;
      else
        idx = activeChoice(b, vars, where);
        b.type = 'SubSystem';
        b.params.subsystem = choices{idx}.subsystem;
        b.params = rmfield(b.params, 'Variants');
        ctx = addDiag(ctx, 'info', 'variantResolved', sprintf( ...
          'Only the active variant choice ''%s'' is exported.', fieldOr(choices{idx}, 'name', '')), where);
      end
    end
    if isfield(b, 'params') && isfield(b.params, 'subsystem') && isstruct(b.params.subsystem)
      [b.params.subsystem, ctx] = resolveVariants(b.params.subsystem, vars, 0, ctx, where);
    end
    blocks{k} = b;
  end
  d.blocks = blocks;
end
%=============================================================================
function [files, ctx] = exportVariants(m, vb, vars, opts, ctx)
  % Each choice is a variant .ssd of the package; the active one is
  % SystemStructure.ssd.
  choices = asCell(vb.params.Variants);
  active = activeChoice(vb, vars, [opts.name, '.', vb.id]);
  files = {};
  used = {'SystemStructure'};
  for k = 1:numel(choices)
    c = choices{k};
    [x, ~, ctx] = exportSystem(c.subsystem, opts.name, [opts.name, '.', fieldOr(c, 'name', '')], true, ctx);
    text = documentXml(m, opts, x, ctx);
    if k == active
      file = 'SystemStructure.ssd';
    else
      [stem, used] = uniqueName(regexprep(fieldOr(c, 'name', 'variant'), '[^a-zA-Z0-9_-]', '_'), used);
      file = [stem, '.ssd'];
      files{end + 1} = file; %#ok<AGROW>
    end
    writeText(fullfile(ctx.stage, file), text);
  end
  ctx = addDiag(ctx, 'info', 'variants', sprintf( ...
    'The %d choices of the Variant Subsystem are the variants of the package.', numel(choices)), vb.id);
end
%=============================================================================
function diags = writeVariants(sspFile, staged, files, opts)
  % The variant .ssd files, converted to the requested version like the main
  % one, replace their staged copies in the package; then the package is
  % validated.
  diags = struct('level', {}, 'code', {}, 'message', {}, 'where', {});
  work = tempname();
  mkdir(work);
  cleanup = onCleanup(@() removeDir(work)); %#ok<NASGU>
  unzip(sspFile, [work, '/pkg']);
  for k = 1:numel(files)
    sv = NFlow.ssp.read(staged, 'Variant', files{k});
    tmp = [work, '/v', num2str(k), '.ssp'];
    d = NFlow.ssp.write(tmp, sv, 'SSPVersion', opts.version, 'Tolerant', opts.tolerant, 'Validate', false);
    diags = appendDiags(diags, d);
    unzip(tmp, [work, '/v', num2str(k)]);
    copyfile([work, '/v', num2str(k), '/', files{k}], [work, '/pkg/', files{k}]);
  end
  delete(sspFile);
  zip(sspFile, listEntries([work, '/pkg']), [work, '/pkg/']);
  if opts.validate
    [valid, report] = NFlow.ssp.validate(sspFile);
    for k = 1:numel(report)
      diags(end + 1) = struct('level', report(k).level, 'code', ['validation:', report(k).check], ...
        'message', sprintf('line %d: %s', report(k).line, report(k).message), 'where', report(k).file); %#ok<AGROW>
    end
    if ~valid
      bad = report(strcmp({report.level}, 'error'));
      msg = strjoin(arrayfun(@(r) sprintf('%s:%d: %s', r.file, r.line, r.message), bad, 'UniformOutput', false), newline);
      error('Nelson:nflow_ssp:invalidOutput', 'The written SSP file is not valid:\n%s', msg);
    end
  end
end
%=============================================================================
function [vars, ctx] = fmuVariables(file, where, ctx)
  % Connectors of an FMU, with the exact SSP 2.0 types, in variable order.
  vars = struct('name', {}, 'kind', {}, 'type', {}, 'dims', {}, 'clockXml', {}, 'clockRefs', {});
  try
    j = jsondecode(nelson.nflow.internal.fmiInspectJson(file));
  catch ex
    j = struct('success', false, 'message', ex.message);
  end
  if ~isfield(j, 'success') || ~isequal(j.success, true)
    ctx = addDiag(ctx, 'warning', 'fmuNotInspected', ...
      'The FMU cannot be inspected: its connectors are not declared.', where);
    return
  end
  list = asCell(fieldOr(j, 'variables', {}));
  vrs = zeros(1, numel(list));
  for k = 1:numel(list)
    vrs(k) = double(fieldOr(list{k}, 'valueReference', -1));
  end
  for k = 1:numel(list)
    v = list{k};
    switch v.causality
      case {'input', 'output', 'parameter', 'calculatedParameter', 'structuralParameter'}
        kind = v.causality;
      otherwise
        continue
    end
    [t, ok] = fmiType(fieldOr(v, 'dataType', 'Float64'));
    if ~ok
      ctx = addDiag(ctx, 'warning', 'unsupportedVariable', sprintf( ...
        'Variable ''%s'' of type ''%s'' has no SSP connector type: it is not declared.', ...
        v.name, fieldOr(v, 'dataType', '')), where);
      continue
    end
    dims = 1;
    if isfield(v, 'arraySize') && isnumeric(v.arraySize) && ~isempty(v.arraySize)
      dims = double(v.arraySize(:)');
    end
    % Clock connectors carry their interval; clocked connectors name their
    % clocks (SSP 2.0).
    clockXml = '';
    if strcmp(t, 'Clock')
      attrs = '';
      iv = fieldOr(v, 'intervalVariability', '');
      if any(strcmp(iv, {'constant', 'fixed', 'tunable', 'changing', 'countdown', 'triggered'}))
        attrs = sprintf(' intervalVariability="%s"', iv);
      end
      if isfield(v, 'intervalDecimal')
        attrs = [attrs, sprintf(' intervalDecimal="%s"', ssp_num2str(double(v.intervalDecimal)))]; %#ok<AGROW>
      end
      if isfield(v, 'shiftDecimal')
        attrs = [attrs, sprintf(' shiftDecimal="%s"', ssp_num2str(double(v.shiftDecimal)))]; %#ok<AGROW>
      end
      clockXml = sprintf('<ssc:Clock%s/>', attrs);
    end
    clockRefs = '';
    if isfield(v, 'clocks')
      for c = double(v.clocks(:)')
        i = find(vrs == c, 1);
        if ~isempty(i)
          clockRefs = [clockRefs, sprintf('<ssd:Clock name="%s"/>', esc(list{i}.name))]; %#ok<AGROW>
        end
      end
    end
    vars(end + 1) = struct('name', v.name, 'kind', kind, 'type', t, 'dims', dims, ...
      'clockXml', clockXml, 'clockRefs', clockRefs); %#ok<AGROW>
  end
end
%=============================================================================
function [t, ok] = fmiType(dataType)
  ok = true;
  switch dataType
    case {'Real', 'Float64'}
      t = 'Float64';
    case {'Float32', 'Int8', 'Int16', 'Int32', 'Int64', 'UInt8', 'UInt16', 'UInt32', 'UInt64', ...
        'Boolean', 'String', 'Binary', 'Clock'}
      t = dataType;
    case {'Integer', 'Enumeration'}
      t = 'Int32';
    otherwise
      t = '';
      ok = false;
  end
end
%=============================================================================
function [rel, ctx] = parameterFile(values, vars, ename, ctx)
  % Parameter values of a component, as an SSP 2.0 parameter set.
  names = fieldnames(values);
  body = '';
  for k = 1:numel(names)
    name = names{k};
    v = values.(name);
    t = 'Float64';
    i = find(strcmp({vars.name}, name), 1);
    if ~isempty(i)
      t = vars(i).type;
    end
    body = [body, sprintf('<ssv:Parameter name="%s">%s</ssv:Parameter>\n', esc(name), ...
      parameterValueXml(t, v))]; %#ok<AGROW>
  end
  text = sprintf(['<?xml version="1.0" encoding="UTF-8"?>\n<ssv:ParameterSet version="2.0" name="%s" ', ...
    'xmlns:ssv="http://ssp-standard.org/SSP1/SystemStructureParameterValues" ', ...
    'xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon">\n<ssv:Parameters>\n%s', ...
    '</ssv:Parameters>\n</ssv:ParameterSet>\n'], esc(ename), body);
  [rel, ctx] = reserveResource(ename, '.ssv', ctx);
  target = fullfile(ctx.stage, strrep(rel, '/', filesep));
  ensureDir(fileparts(target));
  writeText(target, text);
end
%=============================================================================
function x = parameterValueXml(t, v)
  if iscell(v)
    v = v{1};
  end
  if islogical(v) || strcmp(t, 'Boolean')
    x = sprintf('<ssv:Boolean value="%s"/>', ternary(logical(v), 'true', 'false'));
  elseif ischar(v) || isstring(v)
    x = sprintf('<ssv:String value="%s"/>', esc(char(v)));
  elseif any(strcmp(t, {'Int8', 'Int16', 'Int32', 'Int64', 'UInt8', 'UInt16', 'UInt32', 'UInt64'}))
    x = sprintf('<ssv:%s value="%s"/>', t, ssp_num2str(round(double(v))));
  elseif strcmp(t, 'Float32')
    x = sprintf('<ssv:Float32 value="%s"/>', ssp_num2str(double(v)));
  else
    x = sprintf('<ssv:Float64 value="%s"/>', ssp_num2str(double(v)));
  end
end
%=============================================================================
function [xml, info, ctx] = emptyComponent(b, ename, inner, ctx)
  % A subsystem that stands for a component without model.
  [ports, info] = systemPorts(inner, asCell(fieldOr(inner, 'blocks', {})), false);
  [connectors, ctx] = portConnectors(ports, ctx);
  xml = sprintf('<ssd:Component name="%s">\n', esc(ename));
  if ~isempty(connectors)
    xml = [xml, '<ssd:Connectors>', newline, connectors, '</ssd:Connectors>', newline];
  end
  xml = [xml, geometryXml(b), '</ssd:Component>', newline];
end
%=============================================================================
function [xml, info, ctx] = subsystemComponent(b, ename, inner, where, ctx)
  % A subsystem made of NFlow blocks is exported as an FMU component.
  file = [tempname(), '.nflow'];
  d = inner;
  d.blocks = asCell(fieldOr(inner, 'blocks', {}));
  % Its ports become the variables of the FMU, named and numbered as the
  % connectors of the component.
  [ports, ~] = systemPorts(inner, d.blocks, false);
  ids = cellfun(@(x) x.id, d.blocks, 'UniformOutput', false);
  kinds = {'input', 'output'};
  for s = 1:numel(kinds)
    n = 0;
    for i = find(strcmp({ports.kind}, kinds{s}))
      parts = strsplit(ports(i).id, '|');
      for j = 1:numel(parts)
        k = find(strcmp(ids, parts{j}), 1);
        n = n + 1;
        d.blocks{k}.params.name = ports(i).name;
        d.blocks{k}.params.Port = n;
      end
    end
  end
  d.version = '1.0.0';
  d.format = 'nflow-3';
  d.name = ename;
  d.sampleTime = fieldOr(ctx.model, 'sampleTime', 0.01);
  d.runtime = fieldOr(ctx.model, 'runtime', 10);
  d.startTime = fieldOr(ctx.model, 'startTime', 0);
  d.solver = fieldOr(ctx.model, 'solver', 'discrete');
  d.variables = fieldOr(ctx.model, 'variables', '');
  writeText(file, jsonencode(normalizeDiagram(d)));
  cleanup = onCleanup(@() removeFile(file)); %#ok<NASGU>
  outDir = [tempname(), '_fmu'];
  try
    fmu = NFlow.exportfmu(file, outDir);
  catch ex
    ctx = addDiag(ctx, 'warning', 'subsystemNotExported', sprintf( ...
      'The subsystem cannot be exported as an FMU (%s): an empty component is written.', ex.message), where);
    [xml, info, ctx] = emptyComponent(b, ename, inner, ctx);
    return
  end
  ctx = addDiag(ctx, 'info', 'subsystemAsFmu', 'The subsystem is exported as an FMI 3.0 FMU component.', where);
  fb = struct('id', b.id, 'type', 'fmu', 'params', struct('path', fmu, 'resourceName', ename), ...
    'x', fieldOr(b, 'x', 0), 'y', fieldOr(b, 'y', 0));
  [xml, info, ctx] = fmuComponent(fb, ename, where, ctx);
  ctx.pathMap(end, :) = [];
  % The ports of the block follow the order of the subsystem ports.
  info.inputs = {ports(strcmp({ports.kind}, 'input')).name};
  info.outputs = {ports(strcmp({ports.kind}, 'output')).name};
end
%=============================================================================
function [systemXml, ctx] = exportWholeModel(m, name, ctx)
  % A model of NFlow blocks only: the whole model is one FMU component, and its
  % Inports and Outports are the connectors of the system.
  ename = regexprep(name, '[^A-Za-z0-9_]', '_');
  if isempty(ename)
    ename = 'Model';
  end
  file = ctx.modelFile;
  outDir = [tempname(), '_fmu'];
  fmu = NFlow.exportfmu(file, outDir);
  ctx = addDiag(ctx, 'info', 'modelAsFmu', 'The model is exported as one FMI 3.0 FMU component.', name);
  fb = struct('id', ename, 'type', 'fmu', 'params', struct('path', fmu, 'resourceName', ename), 'x', 80, 'y', 80);
  [compXml, info, ctx] = fmuComponent(fb, ename, [name, '.', ename], ctx);
  ctx.pathMap(end, :) = [];
  connectors = '';
  conns = '';
  for k = 1:numel(info.inputs)
    connectors = [connectors, sprintf('<ssd:Connector name="%s" kind="input"><ssc:Float64/></ssd:Connector>\n', ...
      esc(info.inputs{k}))]; %#ok<AGROW>
    conns = [conns, sprintf('<ssd:Connection startConnector="%s" endElement="%s" endConnector="%s"/>\n', ...
      esc(info.inputs{k}), esc(ename), esc(info.inputs{k}))]; %#ok<AGROW>
  end
  for k = 1:numel(info.outputs)
    connectors = [connectors, sprintf('<ssd:Connector name="%s" kind="output"><ssc:Float64/></ssd:Connector>\n', ...
      esc(info.outputs{k}))]; %#ok<AGROW>
    conns = [conns, sprintf('<ssd:Connection startElement="%s" startConnector="%s" endConnector="%s"/>\n', ...
      esc(ename), esc(info.outputs{k}), esc(info.outputs{k}))]; %#ok<AGROW>
  end
  systemXml = sprintf('<ssd:System name="%s">\n', esc(name));
  if ~isempty(connectors)
    systemXml = [systemXml, '<ssd:Connectors>', newline, connectors, '</ssd:Connectors>', newline];
  end
  systemXml = [systemXml, '<ssd:Elements>', newline, compXml, '</ssd:Elements>', newline];
  if ~isempty(conns)
    systemXml = [systemXml, '<ssd:Connections>', newline, conns, '</ssd:Connections>', newline];
  end
  systemXml = [systemXml, '</ssd:System>', newline];
end
%=============================================================================
function [bindingXml, paramXml, ctx] = systemParameters(d, blocks, isRoot, ctx)
  % Parameter connectors: model variables (root) and the constants that stand
  % for parameter connections, with their values in an inline parameter set.
  names = {};
  values = {};
  types = {};
  units = {};
  descriptions = {};
  if isRoot
    % Typed model parameters, then the variables of the model workspace.
    plist = asCell(fieldOr(d, 'parameters', {}));
    for k = 1:numel(plist)
      prm = plist{k};
      v = fieldOr(prm, 'value', []);
      if iscell(v)
        v = cell2mat(v);
      end
      if ~isfield(prm, 'name') || ~(isnumeric(v) || islogical(v)) || ~isscalar(v)
        continue
      end
      [t, ~, ctx] = portType(struct('type', fieldOr(prm, 'dataType', 'double'), 'dims', 1), ctx);
      names{end + 1} = char(prm.name); %#ok<AGROW>
      values{end + 1} = double(v); %#ok<AGROW>
      types{end + 1} = t; %#ok<AGROW>
      units{end + 1} = char(fieldOr(prm, 'unit', '')); %#ok<AGROW>
      descriptions{end + 1} = char(fieldOr(prm, 'description', '')); %#ok<AGROW>
    end
    [vnames, variableValues] = modelVariables(fieldOr(d, 'variables', ''));
    for k = 1:numel(vnames)
      if ~any(strcmp(names, vnames{k}))
        names{end + 1} = vnames{k}; %#ok<AGROW>
        values{end + 1} = variableValues{k}; %#ok<AGROW>
        types{end + 1} = 'Float64'; %#ok<AGROW>
        units{end + 1} = ''; %#ok<AGROW>
        descriptions{end + 1} = ''; %#ok<AGROW>
      end
    end
  end
  for k = 1:numel(blocks)
    b = blocks{k};
    p = fieldOr(b, 'params', struct());
    if strcmp(b.type, 'Constant') && strcmp(fieldOr(p, 'sspRole', ''), 'ParameterConnection')
      name = fieldOr(p, 'sspParameter', b.id);
      if ~any(strcmp(names, name)) && isnumeric(p.Value) && isscalar(p.Value)
        names{end + 1} = name; %#ok<AGROW>
        values{end + 1} = p.Value; %#ok<AGROW>
        types{end + 1} = 'Float64'; %#ok<AGROW>
        units{end + 1} = ''; %#ok<AGROW>
        descriptions{end + 1} = ''; %#ok<AGROW>
      end
    end
  end
  bindingXml = '';
  paramXml = '';
  if isempty(names)
    return
  end
  body = '';
  for k = 1:numel(names)
    paramXml = [paramXml, sprintf('<ssd:Connector name="%s" kind="parameter"%s>%s</ssd:Connector>\n', ...
      esc(names{k}), optAttr('description', descriptions{k}), typeXml(types{k}, units{k}, [], ctx))]; %#ok<AGROW>
    ctx = useUnit(ctx, types{k}, units{k});
    body = [body, sprintf('<ssv:Parameter name="%s">%s</ssv:Parameter>\n', esc(names{k}), ...
      parameterValueXml(types{k}, values{k}))]; %#ok<AGROW>
  end
  bindingXml = sprintf(['<ssd:ParameterBindings><ssd:ParameterBinding><ssd:ParameterValues>\n', ...
    '<ssv:ParameterSet version="2.0" name="parameters">\n<ssv:Parameters>\n%s</ssv:Parameters>\n', ...
    '</ssv:ParameterSet>\n</ssd:ParameterValues></ssd:ParameterBinding></ssd:ParameterBindings>\n'], body);
end
%=============================================================================
function [names, values] = modelVariables(text)
  names = {};
  values = {};
  if isstruct(text)
    f = fieldnames(text);
    for k = 1:numel(f)
      v = text.(f{k});
      if isnumeric(v) && isscalar(v)
        names{end + 1} = f{k}; %#ok<AGROW>
        values{end + 1} = double(v); %#ok<AGROW>
      end
    end
    return
  end
  if ~ischar(text)
    return
  end
  tok = regexp(text, '(?m)^\s*([A-Za-z]\w*)\s*=\s*([^;%\n\r]+)', 'tokens');
  for k = 1:numel(tok)
    v = str2double(strtrim(tok{k}{2}));
    if isfinite(v)
      names{end + 1} = tok{k}{1}; %#ok<AGROW>
      values{end + 1} = v; %#ok<AGROW>
    end
  end
end
%=============================================================================
function src = sourceEnd(id, index, blocks, ids, ports, elems)
  % The connector a signal comes from, or [] when the block is not one.
  src = [];
  k = find(strcmp(ids, id), 1);
  if isempty(k)
    return
  end
  b = blocks{k};
  e = find(strcmp({elems.id}, id), 1);
  if ~isempty(e)
    if index + 1 <= numel(elems(e).outputs)
      src = struct('element', elems(e).name, 'connector', elems(e).outputs{index + 1}, ...
        'unit', unitOf(elems(e).units, elems(e).outputs{index + 1}));
    end
    return
  end
  p = portOf(ports, id);
  if ~isempty(p) && strcmp(p.kind, 'input')
    src = struct('element', '', 'connector', p.name, 'unit', p.unit);
    return
  end
  prm = fieldOr(b, 'params', struct());
  if strcmp(b.type, 'Constant') && strcmp(fieldOr(prm, 'sspRole', ''), 'ParameterConnection')
    src = struct('element', '', 'connector', fieldOr(prm, 'sspParameter', b.id), 'unit', '');
  end
end
%=============================================================================
function [connXml, ctx] = trace(id, index, src, tr, blocks, ids, conns, ports, elems, connXml, ctx, path, depth)
  % Follow a signal to the connectors it reaches.
  k = find(strcmp(ids, id), 1);
  if isempty(k) || depth > numel(blocks)
    return
  end
  b = blocks{k};
  p = fieldOr(b, 'params', struct());
  role = fieldOr(p, 'sspRole', '');
  e = find(strcmp({elems.id}, id), 1);
  port = portOf(ports, id);
  dst = [];
  if ~isempty(e)
    if index + 1 <= numel(elems(e).inputs)
      dst = struct('element', elems(e).name, 'connector', elems(e).inputs{index + 1}, ...
        'unit', unitOf(elems(e).units, elems(e).inputs{index + 1}));
    end
  elseif ~isempty(port) && strcmp(port.kind, 'output')
    dst = struct('element', '', 'connector', port.name, 'unit', port.unit);
  elseif any(strcmp(role, {'LinearTransformation', 'UnitConversion'})) || endsWith(role, 'MappingTransformation') ...
      || strcmp(b.type, 'UnitConversion')
    switch b.type
      case 'UnitConversion'
        [g, o, ok, msg] = nelson.nflow.internal.unitConversion(char(fieldOr(p, 'InputUnit', '')), ...
          char(fieldOr(p, 'OutputUnit', '')));
        if ~ok
          ctx = addDiag(ctx, 'warning', 'invalidUnitConversion', ...
            sprintf('Unit Conversion block ''%s'': %s; it is exported as a direct connection.', b.id, msg), ...
            [path, '.', b.id]);
        else
          tr.unit = true;
          tr.factor = tr.factor * g;
          tr.offset = tr.offset * g + o;
        end
      case 'Gain'
        g = double(p.Gain);
        if strcmp(role, 'UnitConversion')
          tr.unit = true;
        end
        tr.factor = tr.factor * g;
        tr.offset = tr.offset * g;
      case 'Bias'
        if strcmp(role, 'UnitConversion')
          tr.unit = true;
        end
        tr.offset = tr.offset + double(p.Bias);
      case 'Lookup_n-D'
        if ~isOneDimensionalLookup(p) || ~isempty(tr.mapping)
          tr.ok = false;
        end
        tr.mapping = struct('kind', strrep(role, 'MappingTransformation', ''), ...
          'x', double(p.BreakpointsForDimension1(:)'), 'y', double(p.Table(:)'));
    end
    for i = 1:numel(conns)
      if strcmp(conns{i}.from, id)
        [connXml, ctx] = trace(conns{i}.to, conns{i}.toIndex, src, tr, blocks, ids, conns, ports, elems, ...
          connXml, ctx, path, depth + 1);
      end
    end
    return
  elseif strcmp(b.type, 'Goto')
    % A Goto block and its From blocks (same GotoTag): the signal goes on
    % from the From blocks.
    tag = labelTag(b);
    for i = 1:numel(blocks)
      o = blocks{i};
      if strcmp(o.type, 'From') && strcmp(labelTag(o), tag)
        for j = 1:numel(conns)
          if strcmp(conns{j}.from, o.id)
            [connXml, ctx] = trace(conns{j}.to, conns{j}.toIndex, src, tr, blocks, ids, conns, ports, elems, ...
              connXml, ctx, path, depth + 1);
          end
        end
      end
    end
    return
  else
    return
  end
  if isempty(dst)
    return
  end
  where = sprintf('%s: %s.%s -> %s.%s', path, src.element, src.connector, dst.element, dst.connector);
  % A unit conversion is implied by the units of both ends; otherwise it is
  % kept as a linear transformation.
  impliedByUnits = tr.unit && ~isempty(src.unit) && ~isempty(dst.unit) && hasUnit(ctx, src.unit) ...
    && hasUnit(ctx, dst.unit);
  if impliedByUnits
    [f0, o0] = unitConversion(ctx, src.unit, dst.unit);
    % What remains once the unit conversion is taken out.
    factor = tr.factor / f0;
    offset = (tr.offset - o0) / f0;
  else
    factor = tr.factor;
    offset = tr.offset;
  end
  child = '';
  if ~tr.ok || (~isempty(tr.mapping) && (abs(factor - 1) > 1e-12 || abs(offset) > 1e-12))
    ctx = addDiag(ctx, 'warning', 'combinedTransformation', ...
      'A mapping combined with another transformation cannot be exported: the connection is direct.', where);
  elseif ~isempty(tr.mapping)
    child = mappingXml(tr.mapping, ctx);
  elseif abs(factor - 1) > 1e-12 || abs(offset) > 1e-12
    child = sprintf('<ssc:LinearTransformation factor="%s" offset="%s"/>', ssp_num2str(factor), ssp_num2str(offset));
  end
  attrs = '';
  if ~isempty(src.element)
    attrs = [attrs, sprintf(' startElement="%s"', esc(src.element))];
  end
  attrs = [attrs, sprintf(' startConnector="%s"', esc(src.connector))];
  if ~isempty(dst.element)
    attrs = [attrs, sprintf(' endElement="%s"', esc(dst.element))];
  end
  attrs = [attrs, sprintf(' endConnector="%s"', esc(dst.connector))];
  if tr.unit && ~impliedByUnits
    attrs = [attrs, ' suppressUnitConversion="true"'];
  end
  line = '';
  if isempty(child)
    line = sprintf('<ssd:Connection%s/>\n', attrs);
  else
    line = sprintf('<ssd:Connection%s>%s</ssd:Connection>\n', attrs, child);
  end
  if ~contains(connXml, line)
    connXml = [connXml, line];
  end
end
%=============================================================================
function x = mappingXml(map, ctx)
  kind = map.kind;
  entries = '';
  for k = 1:numel(map.x)
    switch kind
      case 'Boolean'
        s = ternary(map.x(k) ~= 0, 'true', 'false');
        t = ternary(map.y(k) ~= 0, 'true', 'false');
      case 'Enumeration'
        s = enumLiteral(ctx, map.x(k));
        t = enumLiteral(ctx, map.y(k));
      otherwise
        s = ssp_num2str(map.x(k));
        t = ssp_num2str(map.y(k));
    end
    entries = [entries, sprintf('<ssc:MapEntry source="%s" target="%s"/>', esc(s), esc(t))]; %#ok<AGROW>
  end
  x = sprintf('<ssc:%sMappingTransformation>%s</ssc:%sMappingTransformation>', kind, entries, kind);
end
%=============================================================================
function name = enumLiteral(ctx, value)
  name = ssp_num2str(value);
  types = asCell(fieldOr(ctx.model, 'enumTypes', {}));
  for k = 1:numel(types)
    lit = asCell(fieldOr(types{k}, 'literals', {}));
    for i = 1:numel(lit)
      if double(lit{i}.value) == value
        name = lit{i}.name;
        return
      end
    end
  end
end
%=============================================================================
function text = documentXml(m, opts, systemXml, ctx)
  attrs = sprintf(' generationTool="Nelson NFlow" generationDateAndTime="%s"', ...
    datestr(now(), 'yyyy-mm-ddTHH:MM:SSZ'));
  if isfield(m, 'comments') && ischar(m.comments) && ~isempty(m.comments)
    attrs = [attrs, optAttr('description', m.comments)];
  end
  preserved = asCell(metadataField(m, 'attributes', {}));
  for k = 1:numel(preserved)
    a = preserved{k};
    if ~strcmp(a.name, 'description') || ~contains(attrs, 'description=')
      attrs = [attrs, optAttr(a.name, a.value)]; %#ok<AGROW>
    end
  end
  text = sprintf(['<?xml version="1.0" encoding="UTF-8"?>\n<ssd:SystemStructureDescription version="2.0" ', ...
    'name="%s"%s xmlns:ssd="http://ssp-standard.org/SSP1/SystemStructureDescription" ', ...
    'xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon" ', ...
    'xmlns:ssv="http://ssp-standard.org/SSP1/SystemStructureParameterValues">\n'], esc(opts.name), attrs);
  text = [text, systemXml];
  text = [text, enumerationsXml(m)];
  text = [text, unitsXml(ctx)];
  % The run window.
  exp = sprintf('<ssd:DefaultExperiment startTime="%s" stopTime="%s"', ...
    ssp_num2str(double(fieldOr(m, 'startTime', 0))), ssp_num2str(double(runtimeOf(m))));
  expAnnotations = asCell(metadataField(m, 'experimentAnnotations', {}));
  if isempty(expAnnotations)
    text = [text, exp, '/>', newline];
  else
    text = [text, exp, '>', newline, '<ssd:Annotations>', newline, strjoin(expAnnotations, newline), newline, ...
      '</ssd:Annotations>', newline, '</ssd:DefaultExperiment>', newline];
  end
  text = [text, preservedXml(metadataField(m, 'metaData', {}))];
  % Simulation settings and preserved annotations.
  sim = '';
  names = {'solver', 'sampleTime', 'relTol', 'absTol', 'maxStep', 'minStep', 'initialStep', ...
    'zeroCrossControl', 'iterativeCoupling', 'couplingMethod', 'couplingMaxIter', 'couplingTol'};
  for k = 1:numel(names)
    if isfield(m, names{k}) && ~isempty(m.(names{k}))
      v = m.(names{k});
      if islogical(v)
        v = ternary(v, 'true', 'false');
      elseif isnumeric(v)
        v = ssp_num2str(double(v));
      end
      sim = [sim, sprintf(' %s="%s"', names{k}, esc(char(v)))]; %#ok<AGROW>
    end
  end
  annotations = sprintf(['<ssc:Annotation type="org.nelson.nflow"><nf:Simulation ', ...
    'xmlns:nf="urn:org.nelson.nflow:ssp"%s/></ssc:Annotation>\n'], sim);
  preservedAnnotations = asCell(metadataField(m, 'annotations', {}));
  if ~isempty(preservedAnnotations)
    annotations = [annotations, strjoin(preservedAnnotations, newline), newline];
  end
  text = [text, '<ssd:Annotations>', newline, annotations, '</ssd:Annotations>', newline];
  text = [text, '</ssd:SystemStructureDescription>', newline];
end
%=============================================================================
function xml = preservedXml(texts)
  % MetaData and Signature elements kept by NFlow.ssp.import.
  texts = asCell(texts);
  xml = '';
  for k = 1:numel(texts)
    xml = [xml, texts{k}, newline]; %#ok<AGROW>
  end
end
%=============================================================================
function copyMetaDataFiles(m, stage, modelDir)
  % The files that the preserved MetaData and Signature elements refer to.
  files = asCell(metadataField(m, 'metaDataFiles', {}));
  for k = 1:numel(files)
    f = files{k};
    src = f.path;
    if ~isfile(src) && ~isempty(modelDir)
      src = fullfile(modelDir, strrep(f.path, '/', filesep));
    end
    if ~isfile(src)
      continue
    end
    target = fullfile(stage, strrep(f.source, '/', filesep));
    if isfile(target)
      continue
    end
    ensureDir(fileparts(target));
    copyfile(src, target);
  end
end
%=============================================================================
function r = runtimeOf(m)
  r = fieldOr(m, 'runtime', 10);
  if ischar(r)
    r = str2double(r);
  end
end
%=============================================================================
function x = enumerationsXml(m)
  x = '';
  types = asCell(fieldOr(m, 'enumTypes', {}));
  for k = 1:numel(types)
    t = types{k};
    items = '';
    lit = asCell(fieldOr(t, 'literals', {}));
    for i = 1:numel(lit)
      items = [items, sprintf('<ssc:Item name="%s" value="%d"/>', esc(lit{i}.name), round(double(lit{i}.value)))]; %#ok<AGROW>
    end
    x = [x, sprintf('<ssc:Enumeration name="%s"%s>%s</ssc:Enumeration>\n', esc(t.name), ...
      optAttr('description', fieldOr(t, 'description', '')), items)]; %#ok<AGROW>
  end
  if ~isempty(x)
    x = ['<ssd:Enumerations>', newline, x, '</ssd:Enumerations>', newline];
  end
end
%=============================================================================
function x = unitsXml(ctx)
  x = '';
  for k = 1:numel(ctx.units)
    u = ctx.units{k};
    if ~any(strcmp(ctx.usedUnits, u.name))
      continue
    end
    b = u.baseUnit;
    attrs = '';
    f = {'kg', 'm', 's', 'A', 'K', 'mol', 'cd', 'rad'};
    for i = 1:numel(f)
      if isfield(b, f{i}) && b.(f{i}) ~= 0
        attrs = [attrs, sprintf(' %s="%d"', f{i}, round(b.(f{i})))]; %#ok<AGROW>
      end
    end
    if isfield(b, 'factor') && b.factor ~= 1
      attrs = [attrs, sprintf(' factor="%s"', ssp_num2str(b.factor))]; %#ok<AGROW>
    end
    if isfield(b, 'offset') && b.offset ~= 0
      attrs = [attrs, sprintf(' offset="%s"', ssp_num2str(b.offset))]; %#ok<AGROW>
    end
    x = [x, sprintf('<ssc:Unit name="%s"%s><ssc:BaseUnit%s/></ssc:Unit>\n', esc(u.name), ...
      optAttr('description', fieldOr(u, 'description', '')), attrs)]; %#ok<AGROW>
  end
  if ~isempty(x)
    x = ['<ssd:Units>', newline, x, '</ssd:Units>', newline];
  end
end
%=============================================================================
function units = unitDefinitions(m)
  units = asCell(metadataField(m, 'units', {}));
end
%=============================================================================
function tf = hasUnit(ctx, name)
  tf = false;
  for k = 1:numel(ctx.units)
    if strcmp(ctx.units{k}.name, name)
      tf = true;
      return
    end
  end
end
%=============================================================================
function ctx = useUnit(ctx, t, unit)
  if any(strcmp(t, {'Float64', 'Float32'})) && ~isempty(unit) && hasUnit(ctx, unit) ...
      && ~any(strcmp(ctx.usedUnits, unit))
    ctx.usedUnits{end + 1} = unit;
  end
end
%=============================================================================
function [factor, offset] = unitConversion(ctx, fromUnit, toUnit)
  a = [];
  b = [];
  for k = 1:numel(ctx.units)
    if strcmp(ctx.units{k}.name, fromUnit)
      a = ctx.units{k}.baseUnit;
    end
    if strcmp(ctx.units{k}.name, toUnit)
      b = ctx.units{k}.baseUnit;
    end
  end
  factor = a.factor / b.factor;
  offset = (a.offset - b.offset) / b.factor;
end
%=============================================================================
function u = unitOf(units, name)
  u = '';
  if isempty(units)
    return
  end
  i = find(strcmp(units(:, 1), name), 1);
  if ~isempty(i)
    u = units{i, 2};
  end
end
%=============================================================================
function units = unitMap(names, values)
  units = cell(0, 2);
  names = asCellstr(names);
  values = asCellstr(values);
  for k = 1:min(numel(names), numel(values))
    if ~isempty(values{k})
      units(end + 1, :) = {names{k}, values{k}}; %#ok<AGROW>
    end
  end
end
%=============================================================================
function x = geometryXml(b)
  % Element geometry in SSP coordinates (y upwards).
  if ~isfield(b, 'x') || ~isfield(b, 'y')
    x = '';
    return
  end
  bx = double(b.x);
  by = double(b.y);
  rot = '';
  if isfield(b, 'rotation') && double(b.rotation) ~= 0
    rot = sprintf(' rotation="%s"', ssp_num2str(double(b.rotation)));
  end
  x = sprintf('<ssd:ElementGeometry x1="%s" y1="%s" x2="%s" y2="%s"%s/>\n', ssp_num2str(bx), ...
    ssp_num2str(-by - 80), ssp_num2str(bx + 120), ssp_num2str(-by), rot);
end
%=============================================================================
function xml = insertGeometry(xml, b, tag)
  % The geometry of a nested system goes after its connectors.
  g = geometryXml(b);
  if isempty(g)
    return
  end
  close = '</ssd:Connectors>';
  i = strfind(xml, close);
  if ~isempty(i)
    xml = [xml(1:i(1) + numel(close)), g, xml(i(1) + numel(close) + 1:end)];
  else
    open = sprintf('<ssd:%s ', tag);
    j = strfind(xml, '>');
    if startsWith(xml, open) && ~isempty(j)
      xml = [xml(1:j(1)), newline, g, xml(j(1) + 1:end)];
    end
  end
end
%=============================================================================
function ctx = embedModel(sspFile, json, opts, ctx)
  % The model goes under extra/org.nelson.nflow/, with the signature of the
  % structure written, so that NFlow.ssp.import can give it back unchanged.
  s = NFlow.ssp.read(sspFile);
  sig = ssp_signature(s.ssd);
  text = json;
  for k = 1:size(ctx.pathMap, 1)
    from = jsonencode(ctx.pathMap{k, 1});
    to = jsonencode(['nflow-ssp-resource:/', ctx.pathMap{k, 2}]);
    text = strrep(text, from, to);
  end
  % The file an imported model came from is named without its folder.
  origin = metadataField(ctx.model, 'file', '');
  if ischar(origin) && ~isempty(origin)
    [~, f, e] = fileparts(origin);
    text = strrep(text, jsonencode(origin), jsonencode([f, e]));
  end
  name = regexprep(opts.name, '[^A-Za-z0-9_]', '_');
  dir = tempname();
  mkdir(dir);
  cleanup = onCleanup(@() removeDir(dir)); %#ok<NASGU>
  unzip(sspFile, dir);
  extra = fullfile(dir, 'extra', 'org.nelson.nflow');
  ensureDir(extra);
  writeText(fullfile(extra, [name, '.nflow']), text);
  manifest = struct('model', [name, '.nflow'], 'signature', sig, 'sspVersion', opts.version);
  writeText(fullfile(extra, 'manifest.json'), jsonencode(manifest));
  delete(sspFile);
  zip(sspFile, listEntries(dir), [dir, filesep]);
  ctx = addDiag(ctx, 'info', 'embeddedModel', sprintf('The model is embedded as extra/org.nelson.nflow/%s.nflow.', ...
    name), sspFile);
end
%=============================================================================
function [rel, ctx] = addResource(file, name, ext, ctx)
  % Package path of a component model; one file is copied once.
  i = find(strcmp(ctx.resources(:, 1), file), 1);
  if ~isempty(i)
    rel = ctx.resources{i, 2};
    return
  end
  [rel, ctx] = reserveResource(name, ext, ctx);
  ctx.resources(end + 1, :) = {file, rel};
end
%=============================================================================
function [rel, ctx] = reserveResource(name, ext, ctx)
  base = regexprep(name, '[^A-Za-z0-9_.-]', '_');
  rel = ['resources/', base, ext];
  n = 1;
  while any(strcmpi(ctx.resourceNames, rel))
    n = n + 1;
    rel = sprintf('resources/%s_%d%s', base, n, ext);
  end
  ctx.resourceNames{end + 1} = rel;
end
%=============================================================================
function p = resolvePath(p, baseDir)
  p = char(p);
  if isempty(p)
    return
  end
  if isempty(regexp(p, '^([A-Za-z]:)?[\\/]', 'once')) && ~isempty(baseDir)
    p = fullfile(baseDir, p);
  end
end
%=============================================================================
function tf = isPlaceholder(b)
  p = fieldOr(b, 'params', struct());
  tf = isfield(p, 'sspPlaceholder') && isequal(p.sspPlaceholder, true);
end
%=============================================================================
function tf = isPresentation(b)
  % Blocks that are part of the translation of an SSP structure.
  p = fieldOr(b, 'params', struct());
  role = fieldOr(p, 'sspRole', '');
  tf = any(strcmp(b.type, {'Inport', 'Outport', 'From', 'Goto', 'ToWorkspace', 'comment', 'UnitConversion'})) ...
    || ~isempty(role) ...
    || (strcmp(b.type, 'Constant') && isfield(p, 'Value') && isequal(p.Value, 0) && startsWith(b.id, 'zero_'));
end
%=============================================================================
function inner = innerDiagram(b)
  inner = struct();
  p = fieldOr(b, 'params', struct());
  if isfield(p, 'subsystem') && isstruct(p.subsystem)
    inner = p.subsystem;
  end
end
%=============================================================================
function name = subsystemName(b)
  p = fieldOr(b, 'params', struct());
  name = fieldOr(p, 'name', b.id);
  if isempty(name)
    name = b.id;
  end
end
%=============================================================================
function p = portOf(ports, id)
  p = [];
  for k = 1:numel(ports)
    if any(strcmp(strsplit(ports(k).id, '|'), id))
      p = ports(k);
      return
    end
  end
end
%=============================================================================
function d = normalizeDiagram(d)
  % Lists of a diagram as JSON arrays, at every level.
  f = {'blocks', 'connections'};
  for k = 1:numel(f)
    if isfield(d, f{k})
      d.(f{k}) = asCell(d.(f{k}));
    end
  end
  if isfield(d, 'blocks')
    for k = 1:numel(d.blocks)
      b = d.blocks{k};
      if isfield(b, 'params') && isstruct(b.params) && isfield(b.params, 'subsystem') && isstruct(b.params.subsystem)
        b.params.subsystem = normalizeDiagram(b.params.subsystem);
        d.blocks{k} = b;
      end
    end
  end
end
%=============================================================================
function c = asCell(v)
  if iscell(v)
    c = reshape(v, 1, []);
  elseif isstruct(v)
    c = reshape(num2cell(v), 1, []);
  elseif isempty(v)
    c = {};
  else
    c = {v};
  end
end
%=============================================================================
function c = asCellstr(v)
  if ischar(v)
    c = {v};
  elseif iscell(v)
    c = reshape(v, 1, []);
  elseif isstring(v)
    c = cellstr(v);
  else
    c = {};
  end
end
%=============================================================================
function v = fieldOr(s, name, default)
  if isstruct(s) && isfield(s, name) && ~isempty(s.(name))
    v = s.(name);
  else
    v = default;
  end
end
%=============================================================================
function [name, used] = uniqueName(name, used)
  base = name;
  n = 1;
  while any(strcmp(used, name))
    n = n + 1;
    name = sprintf('%s_%d', base, n);
  end
  used{end + 1} = name;
end
%=============================================================================
function s = optAttr(name, value)
  s = '';
  if ~isempty(value)
    s = sprintf(' %s="%s"', name, esc(char(value)));
  end
end
%=============================================================================
function s = esc(s)
  s = char(s);
  s = strrep(s, '&', '&amp;');
  s = strrep(s, '<', '&lt;');
  s = strrep(s, '>', '&gt;');
  s = strrep(s, '"', '&quot;');
end
%=============================================================================
function r = ternary(c, a, b)
  if c
    r = a;
  else
    r = b;
  end
end
%=============================================================================
function ctx = addDiag(ctx, level, code, message, where)
  ctx.diags = ssp_diag(ctx.diags, level, code, message, where);
end
%=============================================================================
function diags = appendDiags(diags, d)
  for k = 1:numel(d)
    diags = ssp_diag(diags, d(k).level, d(k).code, d(k).message, d(k).where);
  end
end
%=============================================================================
function entries = listEntries(root)
  % Top-level entries of a folder, as absolute paths.
  d = dir(root);
  entries = {};
  for k = 1:numel(d)
    if ~any(strcmp(d(k).name, {'.', '..'}))
      entries{end + 1} = fullfile(root, d(k).name); %#ok<AGROW>
    end
  end
end
%=============================================================================
function writeText(file, text)
  fid = fopen(file, 'wt');
  if fid < 0
    error('Nelson:nflow_ssp:cannotWrite', 'Cannot write %s', file);
  end
  fwrite(fid, text);
  fclose(fid);
end
%=============================================================================
function ensureDir(d)
  if ~isempty(d) && ~isfolder(d)
    mkdir(d);
  end
end
%=============================================================================
function removeDir(d)
  if isfolder(d)
    try
      rmdir(d, 's');
    catch
    end
  end
end
%=============================================================================
function removeFile(f)
  if isfile(f)
    try
      delete(f);
    catch
    end
  end
end
%=============================================================================
function tf = isOneDimensionalLookup(p)
  % A mapping transformation is a one-dimensional table (Lookup_n-D with
  % NumberOfTableDimensions = 1).
  n = fieldOr(p, 'NumberOfTableDimensions', 2);
  if ischar(n) || isstring(n)
    n = str2double(n);
  end
  tf = isnumeric(n) && isscalar(n) && n == 1;
end
%=============================================================================
