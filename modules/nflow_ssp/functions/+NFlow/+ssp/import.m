%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [nflowPath, report] = import(filename, varargin)
  % Import an SSP 1.0 or 2.0 package (.ssp) or description (.ssd) as an NFlow model.
  %   nflowPath = NFlow.ssp.import(filename)
  %   nflowPath = NFlow.ssp.import(filename, destination)
  %   [nflowPath, report] = NFlow.ssp.import(filename, destination, name, value, ...)
  %
  % Options:
  %   'Variant'         root .ssd of the package to import
  %   'Strict'          false (default); true: any approximation or loss is
  %                     an error and no model is written
  %   'Implementation'  preferred FMU interface for components declared
  %                     'any': 'CoSimulation' (default) or 'ModelExchange'
  %   'Name'            name of the .nflow file (default: the file stem)
  %   'Embedded'        false (default); true: a package written by NFlow.ssp.export
  %                     whose structure is unchanged gives back the model it
  %                     was exported from
  %   'AllVariants'     false (default); true: every variant (root .ssd) of
  %                     the package becomes a choice of one Variant Subsystem
  %   'ModelReferences' false (default); true: a component that is an .ssp
  %                     package is imported as its own model and referenced
  %                     by a Model Reference block
  narginchk(1, 16);
  filename = convertStringsToChars(filename);
  destination = '';
  args = varargin;
  if ~isempty(args) && mod(numel(args), 2) == 1
    destination = convertStringsToChars(args{1});
    args(1) = [];
  end
  opts = parseOptions(args);
  if ~ischar(filename) || isempty(filename) || ~isfile(filename)
    error('Nelson:nflow_ssp:fileNotFound', 'File not found: %s', char(filename));
  end
  filename = ssp_full_path(filename);
  if isempty(destination)
    destination = fileparts(filename);
  end
  destination = ssp_full_path(destination);
  if ~isfolder(destination)
    mkdir(destination);
  end
  if isempty(opts.variant)
    pkg = NFlow.ssp.read(filename);
  else
    pkg = NFlow.ssp.read(filename, 'Variant', opts.variant);
  end
  [~, stem] = fileparts(filename);
  if isempty(opts.name)
    opts.name = regexprep(stem, '[^a-zA-Z0-9_]', '_');
  end
  % A package is copied next to the model so that its component models keep
  % their relative layout; a description refers to its files in place.
  baseDir = pkg.directory;
  if pkg.isPackage
    baseDir = fullfile(destination, [opts.name, '_resources']);
    if isfolder(baseDir)
      rmdir(baseDir, 's');
    end
    mkdir(baseDir);
    copyTree(pkg.directory, baseDir);
  end
  doc = pkg.ssd;
  embeddedReport = struct('level', {}, 'code', {}, 'message', {}, 'where', {});
  if opts.embedded && pkg.isPackage
    [nflowPath, embeddedReport, used] = importEmbedded(pkg, doc, baseDir, destination, opts, filename);
    if used
      report = embeddedReport;
      if nargout < 2
        printReport(report);
      end
      return
    end
  end
  ctx = struct('diags', struct('level', {}, 'code', {}, 'message', {}, 'where', {}), ...
    'strict', opts.strict, 'implementation', opts.implementation, ...
    'units', doc.units, 'enums', doc.enumerations, 'names', {cell(0, 2)}, ...
    'loadedDir', pkg.directory, 'baseDir', baseDir, 'modelReferences', opts.modelReferences, ...
    'destination', destination, 'modelName', opts.name);
  % Missing component files are reported by the import itself, with the
  % element path.
  readDiags = pkg.diagnostics;
  if ~isempty(readDiags)
    readDiags = readDiags(~strcmp({readDiags.code}, 'missingSource'));
  end
  ctx.diags = appendDiags(ctx.diags, readDiags);
  ctx.diags = appendDiags(ctx.diags, embeddedReport);
  docDir =rebase(fileparts(doc.path), pkg.directory, baseDir);
  outer = emptyValues();
  if opts.allVariants && pkg.isPackage && numel(pkg.variants) > 1
    [diagram, ctx] = importVariants(filename, pkg, ctx);
    rootParams = {};
  else
    [diagram, ~, ctx, rootParams] = importSystem(doc.system, docDir, outer, ctx, true, doc.system.name);
  end
  d = struct();
  d.version = '1.0.0';
  d.format = 'nflow-3';
  d.metadata = struct('tool', 'Nelson nflow', 'ssp', struct('file', filename, ...
    'version', pkg.version, 'variant', pkg.variant, 'systemName', doc.system.name, ...
    'names', {nameTable(ctx.names)}));
  d.metadata.ssp = preservedContent(d.metadata.ssp, doc);
  d.metadata.ssp = metaDataContent(d.metadata.ssp, doc, docDir, destination);
  d.name = doc.system.name;
  if isempty(d.name)
    d.name = opts.name;
  end
  if ~isempty(doc.description)
    d.comments = doc.description;
  end
  d.blocks = diagram.blocks;
  d.connections = diagram.connections;
  d.variables = '';
  if ~isempty(rootParams)
    d.parameters = rootParams;
  end
  d.startTime = 0;
  d.runtime = 10;
  if doc.defaultExperiment.present
    if isfinite(doc.defaultExperiment.startTime)
      d.startTime = doc.defaultExperiment.startTime;
    end
    if isfinite(doc.defaultExperiment.stopTime)
      d.runtime = doc.defaultExperiment.stopTime;
    else
      d.runtime = d.startTime + 10;
      ctx = addDiag(ctx, 'info', 'noStopTime', ...
        sprintf('The DefaultExperiment has no stop time: the run covers [%g, %g] s.', d.startTime, d.runtime), d.name);
    end
  else
    ctx = addDiag(ctx, 'info', 'noDefaultExperiment', ...
      'No DefaultExperiment: the run covers [0, 10] s.', d.name);
  end
  if d.runtime <= d.startTime
    ctx = addDiag(ctx, 'warning', 'invalidExperiment', ...
      sprintf('The stop time %g is not after the start time %g: the stop time is set to start time + 10 s.', ...
      d.runtime, d.startTime), d.name);
    d.runtime = d.startTime + 10;
  end
  d.sampleTime = 0.01;
  d.solver = 'discrete';
  d = applySimulationAnnotation(d, doc);
  if hasModelExchange(d.blocks) && strcmp(d.solver, 'discrete')
    % Model Exchange components are integrated by the model's solver.
    d.solver = 'ode45';
  end
  if ~isfield(d, 'iterativeCoupling') && hasFmuLoop(d.blocks, d.connections)
    % Components in a feedback loop are coupled by iterations at each step.
    d.iterativeCoupling = true;
    ctx = addDiag(ctx, 'info', 'iterativeCoupling', ['FMU components form a feedback loop: ', ...
      'iterative coupling is enabled.'], d.name);
  end
  if ~isempty(doc.enumerations)
    d.enumTypes = enumTypes(doc.enumerations);
  end
  d.autoRoute = true;
  d.locked = false;
  report = ctx.diags;
  if opts.strict
    bad = report(ismember({report.level}, {'warning', 'error'}));
    if ~isempty(bad)
      msg = strjoin(arrayfun(@(r) sprintf('%s: %s', r.where, r.message), bad, 'UniformOutput', false), newline);
      error('Nelson:nflow_ssp:importNotExact', 'The SSP cannot be imported without approximation:\n%s', msg);
    end
  end
  nflowPath = fullfile(destination, [opts.name, '.nflow']);
  fid = fopen(nflowPath, 'wt');
  if fid < 0
    error('Nelson:nflow_ssp:cannotWrite', 'Cannot write %s', nflowPath);
  end
  fwrite(fid, encodeJson(d));
  fclose(fid);
  if nargout < 2
    printReport(report);
  end
end
%=============================================================================
function opts = parseOptions(args)
  opts = struct('variant', '', 'strict', false, 'implementation', 'CoSimulation', 'name', '', ...
    'embedded', false, 'allVariants', false, 'modelReferences', false);
  if mod(numel(args), 2) ~= 0
    error('Nelson:nflow_ssp:invalidOption', 'Options must be name-value pairs.');
  end
  for k = 1:2:numel(args)
    name = lower(convertStringsToChars(args{k}));
    value = args{k + 1};
    switch name
      case 'variant'
        opts.variant = convertStringsToChars(value);
      case 'strict'
        opts.strict = logical(value);
      case 'implementation'
        value = convertStringsToChars(value);
        if ~any(strcmp(value, {'CoSimulation', 'ModelExchange'}))
          error('Nelson:nflow_ssp:invalidOption', 'Implementation must be ''CoSimulation'' or ''ModelExchange''.');
        end
        opts.implementation = value;
      case 'name'
        opts.name = regexprep(convertStringsToChars(value), '[^a-zA-Z0-9_]', '_');
      case 'embedded'
        opts.embedded = logical(value);
      case 'allvariants'
        opts.allVariants = logical(value);
      case 'modelreferences'
        opts.modelReferences = logical(value);
      otherwise
        error('Nelson:nflow_ssp:invalidOption', 'Unknown option ''%s''.', args{k});
    end
  end
end
%=============================================================================
function [diagram, ctx] = importVariants(filename, pkg, ctx)
  % Every variant of the package is a choice of one Variant Subsystem; the
  % variant read by default is the active choice (label mode). The variants
  % must declare the same input and output connectors.
  choices = {};
  ref = [];
  refConnectors = [];
  loaded = ctx.loadedDir;
  for k = 1:numel(pkg.variants)
    v = pkg.variants{k};
    sv = NFlow.ssp.read(filename, 'Variant', v);
    ctx.loadedDir = sv.directory;
    vdir = rebase(fileparts(sv.ssd.path), sv.directory, ctx.baseDir);
    [~, vname] = fileparts(v);
    [inner, iface, ctx] = importSystem(sv.ssd.system, vdir, emptyValues(), ctx, false, vname);
    if isempty(ref)
      ref = iface;
      refConnectors = sv.ssd.system.connectors;
    elseif ~isequal(iface.inputs, ref.inputs) || ~isequal(iface.outputs, ref.outputs)
      ctx = addDiag(ctx, 'warning', 'variantInterfaceMismatch', ...
        'The variant does not declare the same inputs and outputs as the others: it is not imported.', v);
      continue
    end
    spec = struct('blocks', {inner.blocks}, 'connections', {inner.connections}, ...
      'externalInputs', {inner.externalInputs}, 'externalOutputs', {inner.externalOutputs});
    choices{end + 1} = struct('name', vname, 'condition', '', 'subsystem', spec); %#ok<AGROW>
  end
  ctx.loadedDir = loaded;
  [~, active] = fileparts(pkg.variant);
  blocks = {};
  conns = {};
  used = {'variants'};
  nIn = 0;
  nOut = 0;
  for k = 1:numel(refConnectors)
    c = refConnectors(k);
    if strcmp(c.kind, 'input') && any(strcmp(ref.inputs, c.name))
      nIn = nIn + 1;
      [id, used] = uniqueId(c.name, used);
      blocks{end + 1} = portBlock(id, 'labelSource', c, nIn); %#ok<AGROW>
      conns{end + 1} = wire(id, 0, 'variants', find(strcmp(ref.inputs, c.name), 1) - 1); %#ok<AGROW>
    elseif strcmp(c.kind, 'output') && any(strcmp(ref.outputs, c.name))
      nOut = nOut + 1;
      [id, used] = uniqueId(c.name, used);
      blocks{end + 1} = portBlock(id, 'labelSink', c, nOut); %#ok<AGROW>
      [probe, used] = uniqueId(['out_', c.name], used);
      blocks{end + 1} = struct('id', probe, 'type', 'toWorkspace', 'inputs', 1, 'outputs', 0, ...
        'params', struct('VariableName', variableName(c.name), 'SaveFormat', 'Array', ...
        'Decimation', 1, 'MaxDataPoints', 'inf', 'sspRole', 'OutputLogging')); %#ok<AGROW>
      idx = find(strcmp(ref.outputs, c.name), 1) - 1;
      conns{end + 1} = wire('variants', idx, id, 0); %#ok<AGROW>
      conns{end + 1} = wire('variants', idx, probe, 0); %#ok<AGROW>
    end
  end
  blocks{end + 1} = struct('id', 'variants', 'type', 'variantSubsystem', 'inputs', numel(ref.inputs), ...
    'outputs', numel(ref.outputs), 'params', struct('name', 'variants', 'Variants', {choices}, ...
    'LabelModeActiveChoice', active, 'sspRole', 'Variants'));
  diagram = struct('blocks', {blocks}, 'connections', {conns});
  ctx = addDiag(ctx, 'info', 'variants', sprintf( ...
    'The %d variants of the package are the choices of a Variant Subsystem (active: %s).', ...
    numel(choices), active), 'variants');
end
%=============================================================================
% System translation
%=============================================================================
function [diagram, iface, ctx, rootParams] = importSystem(sys, docDir, outer, ctx, isRoot, sysPath)
  % One SSP system: the root model or the content of a subsystem.
  blocks = {};
  conns = {};
  used = {};
  extIn = {};
  extOut = {};
  rootParams = {};
  [own, ctx] = collectBindings(sys.parameterBindings, ctx, sysPath, docDir);
  vals = mergeValues(own, outer);
  % System connectors become the ports of the model or subsystem.
  ports = struct('name', {}, 'kind', {}, 'id', {}, 'probe', {}, 'value', {}, 'unit', {});
  nIn = 0;
  nOut = 0;
  locals = {};
  for k = 1:numel(sys.connectors)
    c = sys.connectors(k);
    kind = c.kind;
    if strcmp(kind, 'inout')
      ctx = addDiag(ctx, 'warning', 'inoutConnector', ...
        sprintf('Connector ''%s'' has kind inout: it is imported as an input.', c.name), [sysPath, '.', c.name]);
      kind = 'input';
    elseif strcmp(kind, 'unspecified') || isempty(kind)
      ctx = addDiag(ctx, 'info', 'unspecifiedConnector', ...
        sprintf('Connector ''%s'' has no kind: it is imported as an input.', c.name), [sysPath, '.', c.name]);
      kind = 'input';
    end
    switch kind
      case 'input'
        nIn = nIn + 1;
        [id, used] = uniqueId(c.name, used);
        blocks{end + 1} = portBlock(id, 'labelSource', c, nIn); %#ok<AGROW>
        if ~isRoot
          extIn{end + 1} = struct('id', id, 'name', c.name); %#ok<AGROW>
        end
        ports(end + 1) = struct('name', c.name, 'kind', 'input', 'id', id, 'probe', '', 'value', [], ...
          'unit', c.type.unit); %#ok<AGROW>
        ctx = recordName(ctx, [sysPath, '.', c.name], id);
      case 'output'
        nOut = nOut + 1;
        [id, used] = uniqueId(c.name, used);
        blocks{end + 1} = portBlock(id, 'labelSink', c, nOut); %#ok<AGROW>
        probe = '';
        if isRoot
          % Root outputs are also logged, as the composition's observable results.
          [probe, used] = uniqueId(['out_', c.name], used);
          blocks{end + 1} = struct('id', probe, 'type', 'toWorkspace', 'inputs', 1, 'outputs', 0, ...
            'params', struct('VariableName', variableName(c.name), 'SaveFormat', 'Array', ...
            'Decimation', 1, 'MaxDataPoints', 'inf', 'sspRole', 'OutputLogging')); %#ok<AGROW>
        else
          extOut{end + 1} = struct('id', id, 'name', c.name); %#ok<AGROW>
        end
        ports(end + 1) = struct('name', c.name, 'kind', 'output', 'id', id, 'probe', probe, 'value', [], ...
          'unit', c.type.unit); %#ok<AGROW>
        ctx = recordName(ctx, [sysPath, '.', c.name], id);
      case {'parameter', 'calculatedParameter', 'structuralParameter', 'constant'}
        [v, found] = lookupValue(vals, c.name);
        if ~found
          v = [];
          ctx = addDiag(ctx, 'info', 'parameterWithoutValue', ...
            sprintf('Parameter connector ''%s'' has no value.', c.name), [sysPath, '.', c.name]);
        elseif isRoot && (isnumeric(v) || islogical(v)) && isscalar(v) && isvarname(c.name)
          % Root parameters are typed model parameters.
          prm = struct('name', c.name, 'value', double(v), 'dataType', dataTypeOf(c.type.name));
          if ~isempty(c.type.unit)
            prm.unit = c.type.unit;
          end
          if ~isempty(c.description)
            prm.description = c.description;
          end
          rootParams{end + 1} = prm; %#ok<AGROW>
        end
        ports(end + 1) = struct('name', c.name, 'kind', 'parameter', 'id', '', 'probe', '', 'value', v, ...
          'unit', c.type.unit); %#ok<AGROW>
      case 'local'
        % A local connector is a named signal of the system (Goto/From).
        locals{end + 1} = c.name; %#ok<AGROW>
      otherwise
        ctx = addDiag(ctx, 'warning', 'unsupportedConnector', ...
          sprintf('Connector ''%s'' of kind ''%s'' is not imported.', c.name, kind), [sysPath, '.', c.name]);
    end
  end
  % Elements.
  elems = struct('name', {}, 'id', {}, 'inputs', {}, 'outputs', {}, 'params', {}, 'units', {}, ...
    'block', {}, 'geometry', {});
  dict = struct('refs', {cell(0, 2)}, 'writes', {cell(0, 2)}, 'reads', {cell(0, 2)});
  for i = 1:numel(locals)
    dict.refs(end + 1, :) = {['#local:', locals{i}], ''};
  end
  for k = 1:numel(sys.elements)
    e = sys.elements(k);
    path = [sysPath, '.', e.name];
    if strcmp(e.kind, 'SignalDictionaryReference')
      % The entries of the dictionary are named signals (Goto/From labels).
      dict.refs(end + 1, :) = {e.name, e.dictionary};
      continue
    end
    [id, used] = uniqueId(e.name, used);
    ctx = recordName(ctx, path, id);
    elemVals = valuesFor(vals, e.name);
    switch e.kind
      case 'System'
        [inner, innerIface, ctx] = importSystem(e.system, docDir, elemVals, ctx, false, path);
        blk = subsystemBlock(id, e.name, inner, innerIface);
        info = elementInfo(e.name, id, innerIface.inputs, innerIface.outputs, innerIface.params, ...
          connectorUnits(e.system.connectors));
        % Dictionary entries that cross the boundary of the nested system.
        for i = 1:size(innerIface.dictInputs, 1)
          tag = innerIface.dictInputs{i, 1};
          [lid, used] = uniqueId(['from_', tag], used);
          blocks{end + 1} = dictionaryLabel(lid, 'labelSource', tag); %#ok<AGROW>
          conns{end + 1} = wire(lid, 0, id, find(strcmp(innerIface.inputs, tag), 1) - 1); %#ok<AGROW>
          dict.reads(end + 1, :) = innerIface.dictInputs(i, :);
        end
        for i = 1:size(innerIface.dictOutputs, 1)
          tag = innerIface.dictOutputs{i, 1};
          if any(strcmp(dict.writes(:, 1), tag))
            ctx = addDiag(ctx, 'warning', 'multipleDrivers', sprintf(['Signal dictionary entry ''%s'' is ', ...
              'written more than once: only the first writer is kept.'], tag), path);
            continue
          end
          [lid, used] = uniqueId(['goto_', tag], used);
          blocks{end + 1} = dictionaryLabel(lid, 'labelSink', tag); %#ok<AGROW>
          conns{end + 1} = wire(id, find(strcmp(innerIface.outputs, tag), 1) - 1, lid, 0); %#ok<AGROW>
          dict.writes(end + 1, :) = innerIface.dictOutputs(i, :);
        end
      otherwise
        [blk, info, ctx] = importComponent(e, id, path, docDir, elemVals, ctx);
    end
    blocks{end + 1} = blk; %#ok<AGROW>
    info.block = numel(blocks);
    info.geometry = e.geometry;
    elems(end + 1) = info; %#ok<AGROW>
  end
  % Connections.
  fedInputs = {};
  inserted = struct('block', {}, 'from', {}, 'to', {});
  for k = 1:numel(sys.connections)
    c = sys.connections(k);
    where = sprintf('%s: %s.%s -> %s.%s', sysPath, orSystem(c.startElement), c.startConnector, ...
      orSystem(c.endElement), c.endConnector);
    if ~isempty(c.startIndices) || ~isempty(c.endIndices)
      ctx = addDiag(ctx, 'warning', 'indexedConnection', 'Indexed connections are not imported.', where);
      continue
    end
    [srcDict, srcTag] = dictionaryEntry(dict.refs, c.startElement, c.startConnector);
    [dstDict, dstTag] = dictionaryEntry(dict.refs, c.endElement, c.endConnector);
    if ~isempty(srcTag)
      % Reading a dictionary entry or a local connector.
      tag = srcTag;
      [lid, used] = uniqueId(['from_', tag], used);
      blocks{end + 1} = dictionaryLabel(lid, 'labelSource', tag); %#ok<AGROW>
      dict.reads(end + 1, :) = {tag, srcDict};
      src = dictionaryEnd(lid, tag);
    else
      [src, ctx] = resolveEnd(c.startElement, c.startConnector, 'source', ports, elems, ctx, where);
    end
    if ~isempty(dstTag)
      % Writing a dictionary entry or a local connector.
      tag = dstTag;
      if any(strcmp(dict.writes(:, 1), tag))
        ctx = addDiag(ctx, 'warning', 'multipleDrivers', ...
          'The dictionary entry is already written by another connection: this connection is not imported.', where);
        continue
      end
      [lid, used] = uniqueId(['goto_', tag], used);
      blocks{end + 1} = dictionaryLabel(lid, 'labelSink', tag); %#ok<AGROW>
      dict.writes(end + 1, :) = {tag, dstDict};
      dst = dictionaryEnd(lid, tag);
    else
      [dst, ctx] = resolveEnd(c.endElement, c.endConnector, 'target', ports, elems, ctx, where);
    end
    if isempty(src) || isempty(dst)
      continue
    end
    if strcmp(dst.kind, 'parameter')
      % A parameter connection sets the target parameter once, at initialization.
      if strcmp(src.kind, 'parameter') && ~isempty(src.value)
        if dst.element > 0
          b = blocks{elems(dst.element).block};
          b = setParameterValue(b, dst.name, src.value);
          blocks{elems(dst.element).block} = b;
        end
      elseif strcmp(src.kind, 'parameter') && src.element > 0 && dst.element > 0
        % A component parameter (typically a calculatedParameter) feeding
        % another component's parameter: the value is computed when the source
        % initializes, so it is linked and propagated at initialization.
        sb = blocks{elems(src.element).block};
        db = blocks{elems(dst.element).block};
        if strcmp(sb.type, 'fmu') && strcmp(db.type, 'fmu')
          link = struct('parameter', dst.name, 'block', sb.id, 'variable', c.startConnector);
          if isfield(db.params, 'parameterSources')
            db.params.parameterSources{end + 1} = link;
          else
            db.params.parameterSources = {link};
          end
          blocks{elems(dst.element).block} = db;
          ctx = addDiag(ctx, 'info', 'parameterLink', ...
            'The parameter is set from the source component when the model initializes.', where);
        else
          ctx = addDiag(ctx, 'warning', 'parameterLinkNotSupported', ...
            'A parameter link is imported only between FMU components: it is not imported.', where);
        end
      elseif strcmp(src.kind, 'parameter')
        ctx = addDiag(ctx, 'info', 'parameterWithoutValue', 'The source parameter has no value.', where);
      else
        ctx = addDiag(ctx, 'warning', 'signalToParameter', ...
          'A signal driving a parameter is not imported (parameters are set at initialization).', where);
      end
      continue
    end
    if strcmp(src.kind, 'parameter')
      if isempty(src.value) || ~isnumeric(src.value)
        ctx = addDiag(ctx, 'warning', 'parameterWithoutValue', ...
          'The source parameter has no numeric value: the connection is not imported.', where);
        continue
      end
      [cid, used] = uniqueId(['const_', c.startConnector], used);
      blocks{end + 1} = struct('id', cid, 'type', 'constant', 'inputs', 0, 'outputs', 1, ...
        'params', struct('Value', src.value, 'sspRole', 'ParameterConnection', ...
        'sspParameter', c.startConnector)); %#ok<AGROW>
      src = struct('kind', 'signal', 'id', cid, 'index', 0, 'unit', src.unit, 'probe', '', 'element', 0, ...
        'name', c.startConnector, 'value', []);
    end
    key = sprintf('%s#%d', dst.id, dst.index);
    if any(strcmp(fedInputs, key))
      ctx = addDiag(ctx, 'warning', 'multipleDrivers', ...
        'The target is already driven by another connection: this connection is not imported.', where);
      continue
    end
    fedInputs{end + 1} = key; %#ok<AGROW>
    % Transformation, then unit conversion, as inserted blocks.
    chain = {};
    [chain, used, ctx] = transformationBlocks(c.transformation, chain, used, ctx, where, c, ports, elems, src, dst);
    if ~c.suppressUnitConversion
      [chain, used, ctx] = unitBlocks(src.unit, dst.unit, chain, used, ctx, where);
    end
    from = src.id;
    fromIndex = src.index;
    for i = 1:numel(chain)
      blocks{end + 1} = chain{i}; %#ok<AGROW>
      conns{end + 1} = wire(from, fromIndex, chain{i}.id, 0); %#ok<AGROW>
      inserted(end + 1) = struct('block', numel(blocks), 'from', src.id, 'to', dst.id); %#ok<AGROW>
      from = chain{i}.id;
      fromIndex = 0;
    end
    conns{end + 1} = wire(from, fromIndex, dst.id, dst.index); %#ok<AGROW>
    if ~isempty(dst.probe)
      conns{end + 1} = wire(from, fromIndex, dst.probe, 0); %#ok<AGROW>
    end
  end
  % Outputs that nothing drives get a zero source, so the model stays valid.
  for k = 1:numel(ports)
    if strcmp(ports(k).kind, 'output') && ~any(strcmp(fedInputs, sprintf('%s#0', ports(k).id)))
      ctx = addDiag(ctx, 'warning', 'undrivenOutput', ...
        sprintf('Output connector ''%s'' is not connected: it is set to 0.', ports(k).name), ...
        [sysPath, '.', ports(k).name]);
      [zid, used] = uniqueId(['zero_', ports(k).name], used);
      blocks{end + 1} = struct('id', zid, 'type', 'constant', 'inputs', 0, 'outputs', 1, ...
        'params', struct('Value', 0)); %#ok<AGROW>
      conns{end + 1} = wire(zid, 0, ports(k).id, 0); %#ok<AGROW>
      if ~isempty(ports(k).probe)
        conns{end + 1} = wire(zid, 0, ports(k).probe, 0); %#ok<AGROW>
      end
    end
  end
  if isRoot && nOut == 0
    % Without system outputs, the outputs of the top-level elements are
    % logged so that the model has observable results.
    nLogged = 0;
    for k = 1:numel(elems)
      for i = 1:numel(elems(k).outputs)
        [lid, used] = uniqueId(['log_', elems(k).id, '_', elems(k).outputs{i}], used);
        blocks{end + 1} = struct('id', lid, 'type', 'toWorkspace', 'inputs', 1, 'outputs', 0, ...
          'params', struct('VariableName', variableName([elems(k).name, '_', elems(k).outputs{i}]), ...
          'SaveFormat', 'Array', 'Decimation', 1, 'MaxDataPoints', 'inf', 'sspRole', 'SignalLogging')); %#ok<AGROW>
        conns{end + 1} = wire(elems(k).id, i - 1, lid, 0); %#ok<AGROW>
        nLogged = nLogged + 1;
      end
    end
    if nLogged > 0
      ctx = addDiag(ctx, 'info', 'signalLogging', sprintf(['The system has no output connector: ', ...
        'the %d outputs of its elements are logged.'], nLogged), sysPath);
    end
  end
  % Dictionary entries: those of a dictionary defined at an outer level go
  % through ports of this system; an entry that nothing writes is set to 0.
  defined = [{sys.signalDictionaries.name}, {''}];
  dictIn = cell(0, 2);
  dictOut = cell(0, 2);
  for i = 1:size(dict.reads, 1)
    tag = dict.reads{i, 1};
    if any(strcmp(dict.writes(:, 1), tag)) || any(strcmp(dict.reads(1:i - 1, 1), tag))
      continue
    end
    if ~isRoot && ~any(strcmp(defined, dict.reads{i, 2}))
      [pid, used] = uniqueId(['in_', tag], used);
      blocks{end + 1} = struct('id', pid, 'type', 'labelSource', 'inputs', 0, 'outputs', 1, ...
        'params', struct('name', tag, 'label', tag, 'GotoTag', pid, 'isExternalPort', true, ...
        'Port', numel(extIn) + 1, 'sspRole', 'SignalDictionary')); %#ok<AGROW>
      extIn{end + 1} = struct('id', pid, 'name', tag); %#ok<AGROW>
      dictIn(end + 1, :) = dict.reads(i, :); %#ok<AGROW>
    else
      ctx = addDiag(ctx, 'warning', 'dictionaryEntryNotWritten', ...
        sprintf('Signal dictionary entry ''%s'' is not written: it is set to 0.', tag), sysPath);
      [pid, used] = uniqueId(['zero_', tag], used);
      blocks{end + 1} = struct('id', pid, 'type', 'constant', 'inputs', 0, 'outputs', 1, ...
        'params', struct('Value', 0)); %#ok<AGROW>
    end
    [lid, used] = uniqueId(['goto_', tag], used);
    blocks{end + 1} = dictionaryLabel(lid, 'labelSink', tag); %#ok<AGROW>
    conns{end + 1} = wire(pid, 0, lid, 0); %#ok<AGROW>
  end
  for i = 1:size(dict.writes, 1)
    tag = dict.writes{i, 1};
    if isRoot || any(strcmp(defined, dict.writes{i, 2}))
      continue
    end
    [lid, used] = uniqueId(['from_', tag], used);
    blocks{end + 1} = dictionaryLabel(lid, 'labelSource', tag); %#ok<AGROW>
    [pid, used] = uniqueId(['out_', tag], used);
    blocks{end + 1} = struct('id', pid, 'type', 'labelSink', 'inputs', 1, 'outputs', 0, ...
      'params', struct('name', tag, 'label', tag, 'GotoTag', pid, 'isExternalPort', true, ...
      'Port', numel(extOut) + 1, 'sspRole', 'SignalDictionary')); %#ok<AGROW>
    conns{end + 1} = wire(lid, 0, pid, 0); %#ok<AGROW>
    extOut{end + 1} = struct('id', pid, 'name', tag); %#ok<AGROW>
    dictOut(end + 1, :) = dict.writes(i, :); %#ok<AGROW>
  end
  blocks = layout(blocks, conns, elems, inserted);
  diagram = struct('blocks', {blocks}, 'connections', {conns}, ...
    'externalInputs', {extIn}, 'externalOutputs', {extOut});
  paramNames = {};
  for k = 1:numel(ports)
    if strcmp(ports(k).kind, 'parameter')
      paramNames{end + 1} = ports(k).name; %#ok<AGROW>
    end
  end
  iface = struct('inputs', {cellfun(@(x) x.name, extIn, 'UniformOutput', false)}, ...
    'outputs', {cellfun(@(x) x.name, extOut, 'UniformOutput', false)}, 'params', {paramNames}, ...
    'dictInputs', {dictIn}, 'dictOutputs', {dictOut});
end
%=============================================================================
function [d, tag] = dictionaryEntry(refs, elementName, connector)
  % Dictionary and label of a connection end on a signal dictionary reference
  % (dictionary.entry) or on a local connector of the system (its name).
  d = '';
  tag = '';
  if isempty(elementName)
    if any(strcmp(refs(:, 1), ['#local:', connector]))
      tag = connector;
    end
    return
  end
  i = find(strcmp(refs(:, 1), elementName), 1);
  if ~isempty(i)
    d = refs{i, 2};
    tag = [d, '.', connector];
  end
end
%=============================================================================
function b = dictionaryLabel(id, type, tag)
  % A Goto (labelSink) or From (labelSource) block for a dictionary entry.
  if strcmp(type, 'labelSink')
    b = struct('id', id, 'type', type, 'inputs', 1, 'outputs', 0, ...
      'params', struct('name', tag, 'label', tag, 'GotoTag', tag, 'sspRole', 'SignalDictionary'));
  else
    b = struct('id', id, 'type', type, 'inputs', 0, 'outputs', 1, ...
      'params', struct('name', tag, 'label', tag, 'GotoTag', tag, 'sspRole', 'SignalDictionary'));
  end
end
%=============================================================================
function ep = dictionaryEnd(id, tag)
  ep = struct('kind', 'signal', 'id', id, 'index', 0, 'unit', '', 'probe', '', 'element', 0, ...
    'name', tag, 'value', []);
end
%=============================================================================
function info = elementInfo(name, id, inputs, outputs, params, units)
  info = struct('name', name, 'id', id, 'inputs', {inputs}, 'outputs', {outputs}, ...
    'params', {params}, 'units', {units}, 'block', 0, 'geometry', []);
end
%=============================================================================
function units = connectorUnits(connectors)
  units = cell(0, 2);
  for k = 1:numel(connectors)
    if ~isempty(connectors(k).type.unit)
      units(end + 1, :) = {connectors(k).name, connectors(k).type.unit}; %#ok<AGROW>
    end
  end
end
%=============================================================================
function s = orSystem(name)
  s = name;
  if isempty(s)
    s = '(system)';
  end
end
%=============================================================================
function [ep, ctx] = resolveEnd(elementName, connector, role, ports, elems, ctx, where)
  % Port of a connection end: a system connector or an element connector.
  ep = [];
  base = struct('kind', 'signal', 'id', '', 'index', 0, 'unit', '', 'probe', '', 'element', 0, ...
    'name', connector, 'value', []);
  if isempty(elementName)
    k = find(strcmp({ports.name}, connector), 1);
    if isempty(k)
      ctx = addDiag(ctx, 'warning', 'invalidConnection', ...
        sprintf('Unknown system connector ''%s'': the connection is not imported.', connector), where);
      return
    end
    p = ports(k);
    ep = base;
    ep.unit = p.unit;
    if strcmp(p.kind, 'parameter')
      ep.kind = 'parameter';
      ep.value = p.value;
      return
    end
    if strcmp(role, 'source') && strcmp(p.kind, 'input') || strcmp(role, 'target') && strcmp(p.kind, 'output')
      ep.id = p.id;
      ep.probe = p.probe;
      return
    end
    ctx = addDiag(ctx, 'warning', 'invalidConnection', ...
      sprintf('System connector ''%s'' (%s) cannot be a connection %s.', connector, p.kind, role), where);
    ep = [];
    return
  end
  k = find(strcmp({elems.name}, elementName), 1);
  if isempty(k)
    ctx = addDiag(ctx, 'warning', 'invalidConnection', ...
      sprintf('Unknown element ''%s'': the connection is not imported.', elementName), where);
    return
  end
  el = elems(k);
  ep = base;
  ep.element = k;
  ep.id = el.id;
  u = find(strcmp(el.units(:, 1), connector), 1);
  if ~isempty(u)
    ep.unit = el.units{u, 2};
  end
  if strcmp(role, 'source')
    idx = find(strcmp(el.outputs, connector), 1);
  else
    idx = find(strcmp(el.inputs, connector), 1);
  end
  if ~isempty(idx)
    ep.index = idx - 1;
    return
  end
  if any(strcmp(el.params, connector))
    ep.kind = 'parameter';
    return
  end
  ctx = addDiag(ctx, 'warning', 'invalidConnection', ...
    sprintf('Element ''%s'' has no %s connector ''%s'': the connection is not imported.', elementName, ...
    ternary(strcmp(role, 'source'), 'output', 'input'), connector), where);
  ep = [];
end
%=============================================================================
function c = wire(from, fromIndex, to, toIndex)
  c = struct('from', from, 'fromIndex', fromIndex, 'to', to, 'toIndex', toIndex);
end
%=============================================================================
function b = portBlock(id, type, c, number)
  % Inport (labelSource) or Outport (labelSink) of the model or of a subsystem,
  % with the signal attributes of the connector.
  params = struct('name', c.name, 'label', c.name, 'GotoTag', c.name, 'isExternalPort', true, ...
    'Port', number, 'DataType', dataTypeOf(c.type.name), 'PortDimensions', dimensionsOf(c.type), ...
    'Unit', c.type.unit, 'Description', c.description);
  if strcmp(type, 'labelSource')
    b = struct('id', id, 'type', type, 'inputs', 0, 'outputs', 1, 'params', params);
  else
    b = struct('id', id, 'type', type, 'inputs', 1, 'outputs', 0, 'params', params);
  end
end
%=============================================================================
function t = dataTypeOf(name)
  switch name
    case {'Real', 'Float64'}
      t = 'double';
    case 'Float32'
      t = 'single';
    case {'Integer', 'Int32', 'Enumeration'}
      t = 'int32';
    case {'Int8', 'Int16', 'Int64', 'UInt8', 'UInt16', 'UInt32', 'UInt64'}
      t = lower(name);
    case 'Boolean'
      t = 'boolean';
    case 'String'
      t = 'string';
    case ''
      t = 'auto';
    otherwise
      t = lower(name);
  end
end
%=============================================================================
function d = dimensionsOf(t)
  d = 1;
  if ~isempty(t.dimensions)
    d = [t.dimensions.size];
    d(~isfinite(d)) = -1;
  end
end
%=============================================================================
function b = subsystemBlock(id, name, inner, iface)
  spec = struct('blocks', {inner.blocks}, 'connections', {inner.connections}, ...
    'externalInputs', {inner.externalInputs}, 'externalOutputs', {inner.externalOutputs});
  b = struct('id', id, 'type', 'subsystem', 'inputs', numel(iface.inputs), ...
    'outputs', numel(iface.outputs), 'params', struct('name', name, 'subsystem', spec));
end
%=============================================================================
% Components
%=============================================================================
function [blk, info, ctx] = importComponent(e, id, path, docDir, vals, ctx)
  [own, ctx] = collectBindings(e.parameterBindings, ctx, path, docDir);
  vals = mergeValues(own, vals);
  kind = ssp_component_kind(e);
  units = connectorUnits(e.connectors);
  switch kind
    case 'fmu'
      [blk, info, ctx] = importFmu(e, id, path, docDir, vals, ctx);
      if isempty(blk)
        [blk, info, ctx] = placeholder(e, id, path, ctx);
      else
        blk = portUnits(blk, units);
        blk = blockAnnotation(blk, e.node);
      end
    case {'ssd', 'ssp'}
      if strcmp(kind, 'ssp') && ctx.modelReferences
        [blk, info, ctx] = importReference(e, id, path, docDir, vals, ctx);
      elseif isstruct(e.document) && ~isempty(e.document)
        innerDir = rebase(fileparts(e.document.path), ctx.loadedDir, ctx.baseDir);
        [inner, iface, ctx] = importSystem(e.document.system, innerDir, vals, ctx, false, path);
        blk = subsystemBlock(id, e.name, inner, iface);
        info = elementInfo(e.name, id, iface.inputs, iface.outputs, iface.params, ...
          connectorUnits(e.document.system.connectors));
      else
        ctx = addDiag(ctx, 'warning', 'unresolvedComponent', ...
          sprintf('The system structure ''%s'' cannot be read: an empty subsystem is used.', e.source), path);
        [blk, info, ctx] = placeholder(e, id, path, ctx);
      end
    case 'modelica'
      [blk, info, ctx] = importModelica(e, id, path, docDir, vals, ctx);
      if isempty(blk)
        [blk, info, ctx] = placeholder(e, id, path, ctx);
      else
        blk = blockAnnotation(blk, e.node);
      end
    case 'empty'
      ctx = addDiag(ctx, 'warning', 'componentWithoutSource', ...
        'Component without source: an empty subsystem with its declared ports is used (not simulable).', path);
      [blk, info, ctx] = placeholder(e, id, path, ctx);
    otherwise
      ctx = addDiag(ctx, 'warning', 'unsupportedComponent', ...
        sprintf('Component type ''%s'' is not supported: an empty subsystem with its declared ports is used.', ...
        e.type), path);
      [blk, info, ctx] = placeholder(e, id, path, ctx);
  end
  if isempty(info.units)
    info.units = units;
  end
end
%=============================================================================
function [blk, info, ctx] = importReference(e, id, path, docDir, vals, ctx)
  % A component package imported as its own model, run by a Model Reference
  % block; the parameter values of the component are model arguments.
  file = ssp_resolve_uri(docDir, e.source);
  info = elementInfo(e.name, id, {}, {}, {}, cell(0, 2));
  if isempty(file) || ~isfile(file)
    ctx = addDiag(ctx, 'error', 'missingSource', sprintf('Component package not found: %s', e.source), path);
    [blk, info, ctx] = placeholder(e, id, path, ctx);
    return
  end
  name = regexprep([ctx.modelName, '_', e.name], '[^a-zA-Z0-9_]', '_');
  [~, sub] = NFlow.ssp.import(file, ctx.destination, 'Name', name, 'Implementation', ctx.implementation, ...
    'ModelReferences', true);
  for k = 1:numel(sub)
    ctx = addDiag(ctx, sub(k).level, sub(k).code, sub(k).message, [path, ': ', sub(k).where]);
  end
  model = jsondecode(fileread(fullfile(ctx.destination, [name, '.nflow'])));
  ins = {};
  outs = {};
  blocks = model.blocks;
  if ~iscell(blocks)
    blocks = num2cell(blocks);
  end
  for k = 1:numel(blocks)
    b = blocks{k};
    if ~isfield(b, 'params') || ~isfield(b.params, 'isExternalPort') || ~isequal(b.params.isExternalPort, true)
      continue
    end
    if strcmp(b.type, 'labelSource')
      ins{end + 1} = b.params.GotoTag; %#ok<AGROW>
    elseif strcmp(b.type, 'labelSink')
      outs{end + 1} = b.params.GotoTag; %#ok<AGROW>
    end
  end
  params = struct('name', e.name, 'ModelName', [name, '.nflow']);
  names = {};
  values = {};
  for k = 1:numel(vals.names)
    v = vals.values{k};
    if (isnumeric(v) || islogical(v)) && isscalar(v)
      names{end + 1} = vals.names{k}; %#ok<AGROW>
      values{end + 1} = double(v); %#ok<AGROW>
    end
  end
  if ~isempty(names)
    params.ParameterArguments = jsonMap(names, values);
  end
  blk = struct('id', id, 'type', 'modelReference', 'inputs', numel(ins), 'outputs', max(1, numel(outs)), ...
    'params', params);
  info = elementInfo(e.name, id, ins, outs, names, connectorUnits(e.connectors));
  ctx = addDiag(ctx, 'info', 'modelReference', ...
    sprintf('The component package is imported as the model %s.nflow, run by a Model Reference block.', name), path);
end
%=============================================================================
function blk = portUnits(blk, units)
  % Units declared by the component connectors, kept on the FMU block ports.
  if isempty(units)
    return
  end
  sides = {'inputNames', 'inputUnits'; 'outputNames', 'outputUnits'};
  for s = 1:size(sides, 1)
    names = blk.params.(sides{s, 1});
    u = repmat({''}, 1, numel(names));
    for k = 1:numel(names)
      i = find(strcmp(units(:, 1), names{k}), 1);
      if ~isempty(i)
        u{k} = units{i, 2};
      end
    end
    if any(~cellfun(@isempty, u))
      blk.params.(sides{s, 2}) = u;
    end
  end
end
%=============================================================================
function [blk, info, ctx] = placeholder(e, id, path, ctx)
  % Empty subsystem with the ports declared by the component's connectors.
  ins = {};
  outs = {};
  params = {};
  for k = 1:numel(e.connectors)
    c = e.connectors(k);
    switch c.kind
      case {'input', 'inout'}
        ins{end + 1} = c.name; %#ok<AGROW>
      case 'output'
        outs{end + 1} = c.name; %#ok<AGROW>
      otherwise
        params{end + 1} = c.name; %#ok<AGROW>
    end
  end
  blocks = {};
  conns = {};
  extIn = {};
  extOut = {};
  used = {};
  for k = 1:numel(ins)
    [pid, used] = uniqueId(ins{k}, used);
    blocks{end + 1} = struct('id', pid, 'type', 'labelSource', 'inputs', 0, 'outputs', 1, ...
      'x', 60, 'y', 60 + 80 * (k - 1), 'rotation', 0, ...
      'params', struct('name', ins{k}, 'label', ins{k}, 'GotoTag', ins{k}, 'isExternalPort', true, 'Port', k)); %#ok<AGROW>
    extIn{end + 1} = struct('id', pid, 'name', ins{k}); %#ok<AGROW>
  end
  for k = 1:numel(outs)
    [pid, used] = uniqueId(outs{k}, used);
    [zid, used] = uniqueId(['zero_', outs{k}], used);
    blocks{end + 1} = struct('id', zid, 'type', 'constant', 'inputs', 0, 'outputs', 1, ...
      'x', 220, 'y', 60 + 80 * (k - 1), 'rotation', 0, 'params', struct('Value', 0)); %#ok<AGROW>
    blocks{end + 1} = struct('id', pid, 'type', 'labelSink', 'inputs', 1, 'outputs', 0, ...
      'x', 380, 'y', 60 + 80 * (k - 1), 'rotation', 0, ...
      'params', struct('name', outs{k}, 'label', outs{k}, 'GotoTag', outs{k}, 'isExternalPort', true, 'Port', k)); %#ok<AGROW>
    conns{end + 1} = wire(zid, 0, pid, 0); %#ok<AGROW>
    extOut{end + 1} = struct('id', pid, 'name', outs{k}); %#ok<AGROW>
  end
  inner = struct('blocks', {blocks}, 'connections', {conns}, 'externalInputs', {extIn}, ...
    'externalOutputs', {extOut});
  iface = struct('inputs', {ins}, 'outputs', {outs}, 'params', {params});
  blk = subsystemBlock(id, e.name, inner, iface);
  blk.params.sspPlaceholder = true;
  info = elementInfo(e.name, id, ins, outs, params, connectorUnits(e.connectors));
  ctx = recordName(ctx, path, id);
end
%=============================================================================
function [blk, info, ctx] = importFmu(e, id, path, docDir, vals, ctx)
  blk = [];
  info = elementInfo(e.name, id, {}, {}, {}, cell(0, 2));
  file = ssp_resolve_uri(docDir, e.source);
  if isempty(file) || ~isfile(file)
    ctx = addDiag(ctx, 'error', 'missingSource', ...
      sprintf('Component model not found: %s', e.source), path);
    return
  end
  ctx = buildSourceFmu(file, path, ctx);
  try
    j = jsondecode(__nflow_fmi_inspect_json__(file));
  catch ex
    j = struct('success', false, 'message', ex.message);
  end
  if ~isfield(j, 'success') || ~j.success
    ver = '';
    if isfield(j, 'fmiVersion')
      ver = char(j.fmiVersion);
    end
    if ~isempty(ver) && ~any(strcmp(ver, {'2.0', '3.0'}))
      msg = sprintf('The component requires FMI 2.0 or 3.0 but is FMI %s: %s', ver, e.source);
    else
      msg = sprintf('The component model cannot be loaded (FMI 2.0 or 3.0 expected): %s', e.source);
    end
    ctx = addDiag(ctx, 'error', 'fmuLoadFailed', msg, path);
    return
  end
  vars = j.variables;
  if ~iscell(vars)
    vars = num2cell(vars);
  end
  ins = {};
  outs = {};
  inW = [];
  outW = [];
  outT = {};
  settable = {};
  for v = 1:numel(vars)
    var = vars{v};
    w = 1;
    if isfield(var, 'arraySize') && isnumeric(var.arraySize) && isscalar(var.arraySize)
      w = max(1, double(var.arraySize));
    end
    switch var.causality
      case 'input'
        if isfield(var, 'dataType') && strcmp(var.dataType, 'Clock') ...
            && isfield(var, 'intervalVariability') && ~strcmp(var.intervalVariability, 'triggered')
          % A periodic input clock is ticked from its interval: no port.
          continue
        end
        ins{end + 1} = var.name; %#ok<AGROW>
        inW(end + 1) = w; %#ok<AGROW>
        settable{end + 1} = var.name; %#ok<AGROW>
      case 'output'
        outs{end + 1} = var.name; %#ok<AGROW>
        outW(end + 1) = w; %#ok<AGROW>
        % Int64 / UInt64 outputs are carried exactly, String / Binary
        % outputs as string signals.
        t = 'double';
        if isfield(var, 'dataType') && any(strcmp(var.dataType, {'Int64', 'UInt64'}))
          t = lower(var.dataType);
        elseif isfield(var, 'dataType') && any(strcmp(var.dataType, {'String', 'Binary'}))
          t = 'string';
        end
        outT{end + 1} = t; %#ok<AGROW>
      case {'parameter', 'structuralParameter'}
        settable{end + 1} = var.name; %#ok<AGROW>
    end
  end
  % The connectors declared by the component are its interface: an FMU
  % input or output that the component does not declare gets no port, so
  % an undeclared input keeps its start value instead of being driven.
  kinds = {};
  declared = {};
  if ~isempty(e.connectors)
    kinds = {e.connectors.kind};
    declared = {e.connectors.name};
  end
  declaredIns = declared(strcmp(kinds, 'input') | strcmp(kinds, 'inout'));
  declaredOuts = declared(strcmp(kinds, 'output') | strcmp(kinds, 'inout'));
  if ~isempty(declaredIns) || ~isempty(declaredOuts)
    keep = ismember(ins, declaredIns);
    ins = ins(keep);
    inW = inW(keep);
    keep = ismember(outs, declaredOuts);
    if any(keep)
      outs = outs(keep);
      outW = outW(keep);
      outT = outT(keep);
    end
  end
  % Interface (CoSimulation -> fmu block, ModelExchange -> fmuMe block).
  cs = isfield(j, 'coSimulation') && j.coSimulation;
  me = isfield(j, 'modelExchange') && j.modelExchange;
  se = isfield(j, 'scheduledExecution') && j.scheduledExecution;
  scheduled = false;
  requested = e.implementation;
  if isempty(requested) || strcmp(requested, 'any')
    requested = ctx.implementation;
    if strcmp(requested, 'CoSimulation') && ~cs && me
      requested = 'ModelExchange';
    elseif strcmp(requested, 'ModelExchange') && ~me && cs
      requested = 'CoSimulation';
    end
  elseif strcmp(requested, 'ScheduledExecution')
    % Model partitions activated by the clocks: an fmu block run with the
    % Scheduled Execution interface.
    if se
      scheduled = true;
    else
      ctx = addDiag(ctx, 'warning', 'implementationNotProvided', ...
        'The FMU provides no Scheduled Execution interface: Co-Simulation is used.', path);
    end
    requested = 'CoSimulation';
  end
  if strcmp(requested, 'CoSimulation') && ~cs && ~scheduled
    if se && ~me
      scheduled = true;
    elseif me
      ctx = addDiag(ctx, 'warning', 'implementationNotProvided', ...
        'The FMU provides no Co-Simulation interface: Model Exchange is used.', path);
      requested = 'ModelExchange';
    else
      ctx = addDiag(ctx, 'error', 'implementationNotProvided', 'The FMU provides no usable interface.', path);
      return
    end
  elseif strcmp(requested, 'ModelExchange') && ~me
    ctx = addDiag(ctx, 'warning', 'implementationNotProvided', ...
      'The FMU provides no Model Exchange interface: Co-Simulation is used.', path);
    requested = 'CoSimulation';
  end
  params = struct('name', e.name, 'path', file);
  params.numInputs = numel(ins);
  params.numOutputs = numel(outs);
  params.inputNames = ins;
  params.outputNames = outs;
  if any(inW > 1)
    params.inputWidths = inW;
  end
  if any(outW > 1)
    params.outputWidths = outW;
  end
  if strcmp(requested, 'CoSimulation') && any(~strcmp(outT, 'double'))
    params.outputDataTypes = outT;
  end
  if scheduled
    params.interfaceType = 'scheduledExecution';
  end
  if strcmp(requested, 'ModelExchange')
    type = 'fmuMe';
    if isfield(j, 'numberOfContinuousStates')
      params.numContinuousStates = j.numberOfContinuousStates;
    end
    if isfield(j, 'numberOfEventIndicators')
      params.numEventIndicators = j.numberOfEventIndicators;
    end
    if isfield(j, 'numberOfClockSurfaces')
      params.numClockSurfaces = j.numberOfClockSurfaces;
    end
  else
    type = 'fmu';
  end
  % Parameter values: the bindings that name a settable variable.
  names = {};
  values = {};
  for k = 1:numel(vals.names)
    nm = vals.names{k};
    v = vals.values{k};
    if ~any(strcmp(settable, nm))
      ctx = addDiag(ctx, 'warning', 'unknownParameter', ...
        sprintf('The FMU has no parameter or input ''%s'': the value is not applied.', nm), path);
      continue
    end
    if islogical(v)
      v = double(v);
    end
    if ~isnumeric(v) || ~isscalar(v)
      ctx = addDiag(ctx, 'warning', 'unsupportedParameterType', ...
        sprintf('Parameter ''%s'' is not a numeric scalar: the value is not applied.', nm), path);
      continue
    end
    i = find(strcmp(names, nm), 1);
    if isempty(i)
      names{end + 1} = nm; %#ok<AGROW>
      values{end + 1} = double(v); %#ok<AGROW>
    else
      values{i} = double(v);
    end
  end
  if ~isempty(names)
    params.parameterValues = jsonMap(names, values);
  end
  % Declared connectors that the FMU does not have.
  for k = 1:numel(e.connectors)
    c = e.connectors(k);
    if any(strcmp(c.kind, {'input', 'output', 'inout'})) && ~any(strcmp([ins, outs], c.name))
      ctx = addDiag(ctx, 'warning', 'unknownConnector', ...
        sprintf('The FMU has no input or output ''%s''.', c.name), path);
    end
  end
  blk = struct('id', id, 'type', type, 'inputs', numel(ins), 'outputs', max(1, numel(outs)), 'params', params);
  paramNames = {};
  for k = 1:numel(e.connectors)
    if any(strcmp(e.connectors(k).kind, {'parameter', 'calculatedParameter', 'structuralParameter', 'constant'}))
      paramNames{end + 1} = e.connectors(k).name; %#ok<AGROW>
    end
  end
  paramNames = unique([paramNames, setdiff(settable, ins)]);
  info = elementInfo(e.name, id, ins, outs, paramNames, connectorUnits(e.connectors));
end
%=============================================================================
function [blk, info, ctx] = importModelica(e, id, path, docDir, vals, ctx)
  % A Modelica component (text/x-modelica) becomes a modelica block: the model
  % is compiled to an FMU when the model runs. Its ports are the declared
  % connectors, matched by name with the variables of the compiled FMU.
  blk = [];
  info = elementInfo(e.name, id, {}, {}, {}, cell(0, 2));
  file = ssp_resolve_uri(docDir, e.source);
  if isempty(file) || ~isfile(file)
    ctx = addDiag(ctx, 'error', 'missingSource', ...
      sprintf('Component model not found: %s', e.source), path);
    return
  end
  model = '';
  tok = regexp(e.type, 'path\s*=\s*"?([^";]+)"?', 'tokens', 'once');
  if ~isempty(tok)
    model = strtrim(tok{1});
  end
  if isempty(model)
    [~, model] = fileparts(file);
  end
  ins = {};
  outs = {};
  paramNames = {};
  for k = 1:numel(e.connectors)
    c = e.connectors(k);
    switch c.kind
      case {'input', 'inout'}
        ins{end + 1} = c.name; %#ok<AGROW>
      case 'output'
        outs{end + 1} = c.name; %#ok<AGROW>
      case {'parameter', 'calculatedParameter', 'structuralParameter', 'constant'}
        paramNames{end + 1} = c.name; %#ok<AGROW>
    end
  end
  params = struct('name', e.name, 'source', '', 'file', strrep(file, '\', '/'), 'modelName', model);
  params.inputNames = ins;
  params.outputNames = outs;
  names = {};
  values = {};
  for k = 1:numel(vals.names)
    v = vals.values{k};
    if islogical(v)
      v = double(v);
    end
    if ~isnumeric(v) || ~isscalar(v)
      ctx = addDiag(ctx, 'warning', 'unsupportedParameterType', ...
        sprintf('Parameter ''%s'' is not a numeric scalar: the value is not applied.', vals.names{k}), path);
      continue
    end
    names{end + 1} = vals.names{k}; %#ok<AGROW>
    values{end + 1} = double(v); %#ok<AGROW>
  end
  if ~isempty(names)
    params.parameterValues = jsonMap(names, values);
  end
  ctx = addDiag(ctx, 'info', 'modelicaComponent', ...
    sprintf('Modelica model ''%s'' is compiled to an FMU when the model runs.', model), path);
  blk = struct('id', id, 'type', 'modelica', 'inputs', numel(ins), 'outputs', max(1, numel(outs)), ...
    'params', params);
  info = elementInfo(e.name, id, ins, outs, unique([paramNames, names]), connectorUnits(e.connectors));
end
%=============================================================================
function b = setParameterValue(b, name, value)
  if islogical(value)
    value = double(value);
  end
  if ~isnumeric(value)
    return
  end
  if isfield(b.params, 'parameterValues')
    m = b.params.parameterValues;
  else
    m = jsonMap({}, {});
  end
  i = find(strcmp(m.nfsspmap__{1}, name), 1);
  if isempty(i)
    m.nfsspmap__{1}{end + 1} = name;
    m.nfsspmap__{2}{end + 1} = double(value);
  else
    m.nfsspmap__{2}{i} = double(value);
  end
  b.params.parameterValues = m;
end
%=============================================================================
% Parameter bindings
%=============================================================================
function v = emptyValues()
  v = struct('names', {{}}, 'values', {{}});
end
%=============================================================================
function v = mergeValues(inner, outer)
  % Outer values are applied last: they take precedence.
  v = struct('names', {[inner.names, outer.names]}, 'values', {[inner.values, outer.values]});
end
%=============================================================================
function v = valuesFor(vals, elementName)
  % Values of an element, from names written 'Element.parameter'.
  v = emptyValues();
  prefix = [elementName, '.'];
  for k = 1:numel(vals.names)
    if strncmp(vals.names{k}, prefix, numel(prefix))
      v.names{end + 1} = vals.names{k}(numel(prefix) + 1:end);
      v.values{end + 1} = vals.values{k};
    end
  end
end
%=============================================================================
function [v, found] = lookupValue(vals, name)
  v = [];
  found = false;
  k = find(strcmp(vals.names, name), 1, 'last');
  if ~isempty(k)
    v = vals.values{k};
    found = true;
  end
end
%=============================================================================
function [vals, ctx] = collectBindings(bindings, ctx, path, docDir)
  % Values of the bindings of an element, in order (a later binding wins).
  vals = emptyValues();
  for k = 1:numel(bindings)
    b = bindings(k);
    if ~isempty(b.type) && ~strcmp(b.type, 'application/x-ssp-parameter-set')
      ctx = addDiag(ctx, 'warning', 'unsupportedBinding', ...
        sprintf('Parameter binding of type ''%s'' is not imported.', b.type), path);
      continue
    end
    if ~isstruct(b.values) || isempty(b.values)
      if ~isempty(b.source)
        ctx = addDiag(ctx, 'warning', 'unresolvedBinding', ...
          sprintf('Parameter values ''%s'' cannot be read.', b.source), path);
      end
      continue
    end
    ps = b.values;
    enums = [ctx.enums, ps.enumerations];
    names = {};
    values = {};
    for i = 1:numel(ps.parameters)
      p = ps.parameters(i);
      [value, ok, ctx] = parameterValue(p.type, enums, ctx, [path, ': ', p.name]);
      if ok
        names{end + 1} = p.name; %#ok<AGROW>
        values{end + 1} = value; %#ok<AGROW>
      end
    end
    if isstruct(b.mapping) && ~isempty(b.mapping)
      [names, values, ctx] = applyMapping(b.mapping, names, values, enums, ctx, path);
    elseif ~isempty(b.mappingSource)
      ctx = addDiag(ctx, 'warning', 'unresolvedMapping', ...
        sprintf('Parameter mapping ''%s'' cannot be read.', b.mappingSource), path);
    end
    for i = 1:numel(names)
      vals.names{end + 1} = [b.prefix, names{i}];
      vals.values{end + 1} = values{i};
    end
  end
end
%=============================================================================
function [value, ok, ctx] = parameterValue(t, enums, ctx, where)
  ok = true;
  value = t.value;
  switch t.name
    case {'Real', 'Float64', 'Float32', 'Integer', 'Int8', 'Int16', 'Int32', 'UInt8', 'UInt16', 'UInt32'}
      value = double(value);
    case {'Int64', 'UInt64'}
      if any(abs(double(value)) > 2^53)
        ctx = addDiag(ctx, 'warning', 'int64Precision', ...
          'A 64-bit value beyond 2^53 loses precision as a double.', where);
      end
      value = double(value);
    case 'Boolean'
      value = logical(value);
    case 'Enumeration'
      [value, ok] = enumValue(t, enums);
      if ~ok
        ctx = addDiag(ctx, 'warning', 'unknownEnumeration', ...
          sprintf('Enumeration item ''%s'' of ''%s'' is not defined: the value is not applied.', ...
          t.text, t.enumeration), where);
      end
    case 'String'
      if iscell(value) && isscalar(value)
        value = value{1};
      end
    otherwise
      ok = false;
      ctx = addDiag(ctx, 'warning', 'unsupportedParameterType', ...
        sprintf('Parameter of type ''%s'' is not imported.', t.name), where);
  end
  if ok && isnumeric(value) && ~isscalar(value)
    ctx = addDiag(ctx, 'warning', 'arrayParameter', 'Array parameter values are not imported.', where);
    ok = false;
  end
end
%=============================================================================
function [value, ok] = enumValue(t, enums)
  value = [];
  ok = false;
  item = t.text;
  if iscell(t.value) && ~isempty(t.value)
    item = t.value{1};
  end
  for k = 1:numel(enums)
    if strcmp(enums(k).name, t.enumeration)
      i = find(strcmp({enums(k).items.name}, item), 1);
      if ~isempty(i)
        value = enums(k).items(i).value;
        ok = true;
      end
      return
    end
  end
end
%=============================================================================
function [names, values, ctx] = applyMapping(map, names, values, enums, ctx, path)
  % Parameter mapping: each entry renames (and transforms) one value.
  outNames = {};
  outValues = {};
  mapped = false(1, numel(names));
  for k = 1:numel(map.entries)
    en = map.entries(k);
    i = find(strcmp(names, en.source), 1, 'last');
    if isempty(i)
      continue
    end
    mapped(i) = true;
    v = values{i};
    tr = en.transformation;
    switch tr.kind
      case 'Linear'
        if isnumeric(v) || islogical(v)
          v = double(v) * tr.factor + tr.offset;
        end
      case {'Boolean', 'Integer', 'Enumeration'}
        [v, okMap] = mapValue(tr, v);
        if ~okMap
          ctx = addDiag(ctx, 'warning', 'unmappedValue', ...
            sprintf('No mapping entry for the value of ''%s''.', en.source), path);
        end
    end
    outNames{end + 1} = en.target; %#ok<AGROW>
    outValues{end + 1} = v; %#ok<AGROW>
  end
  names = [names(~mapped), outNames];
  values = [values(~mapped), outValues];
  if ~isempty(enums)
    % Enumerations are resolved where the values are read.
  end
end
%=============================================================================
function [v, ok] = mapValue(tr, v)
  ok = false;
  key = v;
  if islogical(key)
    if key
      key = 'true';
    else
      key = 'false';
    end
  elseif isnumeric(key)
    key = ssp_num2str(key);
  end
  for k = 1:numel(tr.entries)
    if strcmp(tr.entries(k).source, key)
      t = tr.entries(k).target;
      num = str2double(t);
      if strcmpi(t, 'true')
        v = true;
      elseif strcmpi(t, 'false')
        v = false;
      elseif ~isnan(num)
        v = num;
      else
        v = t;
      end
      ok = true;
      return
    end
  end
end
%=============================================================================
% Connection transformations and unit conversions
%=============================================================================
function [chain, used, ctx] = transformationBlocks(tr, chain, used, ctx, where, c, ports, elems, src, dst) %#ok<INUSD>
  switch tr.kind
    case ''
      return
    case 'Linear'
      if tr.factor ~= 1
        [id, used] = uniqueId('ssp_gain', used);
        chain{end + 1} = struct('id', id, 'type', 'gain', 'inputs', 1, 'outputs', 1, ...
          'params', struct('Gain', tr.factor, 'sspRole', 'LinearTransformation'));
      end
      if tr.offset ~= 0 || tr.factor == 1
        [id, used] = uniqueId('ssp_bias', used);
        chain{end + 1} = struct('id', id, 'type', 'bias', 'inputs', 1, 'outputs', 1, ...
          'params', struct('Bias', tr.offset, 'sspRole', 'LinearTransformation'));
      end
      ctx = addDiag(ctx, 'info', 'linearTransformation', ...
        sprintf('Linear transformation (factor %g, offset %g) imported as Gain and Bias blocks.', tr.factor, tr.offset), where);
    otherwise
      x = zeros(1, numel(tr.entries));
      y = zeros(1, numel(tr.entries));
      ok = numel(tr.entries) > 0;
      for k = 1:numel(tr.entries)
        [x(k), okx] = mappingNumber(tr.entries(k).source, tr.kind, src, ctx);
        [y(k), oky] = mappingNumber(tr.entries(k).target, tr.kind, dst, ctx);
        ok = ok && okx && oky;
      end
      if ~ok || numel(unique(x)) ~= numel(x)
        ctx = addDiag(ctx, 'warning', 'unsupportedMapping', ...
          sprintf('%s mapping cannot be imported: the connection is a direct wire.', tr.kind), where);
        return
      end
      [x, order] = sort(x);
      y = y(order);
      if isscalar(x)
        x = [x, x + 1];
        y = [y, y];
      end
      [id, used] = uniqueId('ssp_mapping', used);
      chain{end + 1} = struct('id', id, 'type', 'lookup1D', 'inputs', 1, 'outputs', 1, ...
        'params', struct('BreakpointsForDimension1', x, 'Table', y, 'InterpMethod', 'Nearest', ...
        'ExtrapMethod', 'Clip', 'sspRole', [tr.kind, 'MappingTransformation']));
      ctx = addDiag(ctx, 'info', 'mappingTransformation', ...
        sprintf('%s mapping imported as a lookup table (nearest value).', tr.kind), where);
  end
end
%=============================================================================
function [v, ok] = mappingNumber(text, kind, ep, ctx) %#ok<INUSL>
  ok = true;
  switch kind
    case 'Boolean'
      v = double(any(strcmpi(text, {'true', '1'})));
    case 'Enumeration'
      v = NaN;
      for k = 1:numel(ctx.enums)
        i = find(strcmp({ctx.enums(k).items.name}, text), 1);
        if ~isempty(i)
          v = ctx.enums(k).items(i).value;
          break
        end
      end
      ok = ~isnan(v);
    otherwise
      v = str2double(text);
      ok = ~isnan(v);
  end
end
%=============================================================================
function [chain, used, ctx] = unitBlocks(fromUnit, toUnit, chain, used, ctx, where)
  if isempty(fromUnit) || isempty(toUnit) || strcmp(fromUnit, toUnit)
    return
  end
  a = findUnit(ctx.units, fromUnit);
  b = findUnit(ctx.units, toUnit);
  [g0, o0, known] = builtinConversion(fromUnit, toUnit);
  if isempty(a) || isempty(b)
    if known
      [chain, used, ctx] = unitConversionBlock(fromUnit, toUnit, chain, used, ctx, where);
      return
    end
    ctx = addDiag(ctx, 'warning', 'unknownUnit', ...
      sprintf('Units ''%s'' and ''%s'' differ but are not both defined: no conversion.', fromUnit, toUnit), where);
    return
  end
  expo = {'kg', 'm', 's', 'A', 'K', 'mol', 'cd', 'rad'};
  for k = 1:numel(expo)
    if a.(expo{k}) ~= b.(expo{k})
      ctx = addDiag(ctx, 'warning', 'incompatibleUnits', ...
        sprintf('Units ''%s'' and ''%s'' are not compatible: no conversion.', fromUnit, toUnit), where);
      return
    end
  end
  % value_SI = factor * value + offset, so target = (fs * x + os - ot) / ft.
  factor = a.factor / b.factor;
  offset = (a.offset - b.offset) / b.factor;
  if known && abs(g0 - factor) <= 1e-9 * abs(factor) && abs(o0 - offset) <= 1e-9 * max(1, abs(offset))
    % The units mean the same as the built-in ones: a Unit Conversion block.
    [chain, used, ctx] = unitConversionBlock(fromUnit, toUnit, chain, used, ctx, where);
    return
  end
  if factor ~= 1
    [id, used] = uniqueId('ssp_unit_gain', used);
    chain{end + 1} = struct('id', id, 'type', 'gain', 'inputs', 1, 'outputs', 1, ...
      'params', struct('Gain', factor, 'sspRole', 'UnitConversion', 'Unit', [fromUnit, ' -> ', toUnit]));
  end
  if offset ~= 0
    [id, used] = uniqueId('ssp_unit_bias', used);
    chain{end + 1} = struct('id', id, 'type', 'bias', 'inputs', 1, 'outputs', 1, ...
      'params', struct('Bias', offset, 'sspRole', 'UnitConversion', 'Unit', [fromUnit, ' -> ', toUnit]));
  end
  ctx = addDiag(ctx, 'info', 'unitConversion', ...
    sprintf('Unit conversion %s -> %s inserted.', fromUnit, toUnit), where);
end
%=============================================================================
function [chain, used, ctx] = unitConversionBlock(fromUnit, toUnit, chain, used, ctx, where)
  [id, used] = uniqueId('ssp_unit', used);
  chain{end + 1} = struct('id', id, 'type', 'unitConversion', 'inputs', 1, 'outputs', 1, ...
    'params', struct('InputUnit', fromUnit, 'OutputUnit', toUnit, 'sspRole', 'UnitConversion'));
  ctx = addDiag(ctx, 'info', 'unitConversion', ...
    sprintf('Unit conversion %s -> %s inserted.', fromUnit, toUnit), where);
end
%=============================================================================
function [gain, bias, ok] = builtinConversion(fromUnit, toUnit)
  % Conversion of the Unit Conversion block between two units, when both are
  % known to it and compatible.
  gain = 1;
  bias = 0;
  ok = false;
  try
    [gain, bias, ok] = __nflow_unit_conversion__(fromUnit, toUnit);
  catch
  end
end
%=============================================================================
function base = findUnit(units, name)
  base = [];
  for k = 1:numel(units)
    if strcmp(units(k).name, name)
      base = units(k).baseUnit;
      return
    end
  end
end
%=============================================================================
% Layout
%=============================================================================
function blocks = layout(blocks, conns, elems, inserted)
  % Element geometry when every element has one, otherwise a left-to-right
  % layout by signal depth. Inserted blocks go between their two ends.
  n = numel(blocks);
  placed = false(1, n);
  ids = cellfun(@(b) b.id, blocks, 'UniformOutput', false);
  haveGeometry = ~isempty(elems) && all(arrayfun(@(e) ~isempty(e.geometry), elems));
  if haveGeometry
    g = [elems.geometry];
    w = abs([g.x2] - [g.x1]);
    w = w(w > 0);
    scale = 1;
    if ~isempty(w)
      scale = 120 / median(w);
    end
    minX = min(min([g.x1], [g.x2]));
    maxY = max(max([g.y1], [g.y2]));
    for k = 1:numel(elems)
      gk = elems(k).geometry;
      i = elems(k).block;
      blocks{i}.x = round(80 + 150 + (min(gk.x1, gk.x2) - minX) * scale);
      blocks{i}.y = round(80 + (maxY - max(gk.y1, gk.y2)) * scale);
      blocks{i}.rotation = mod(round(gk.rotation / 90) * 90, 360);
      placed(i) = true;
    end
  end
  % Depth of every block from the sources (longest path, cycles cut).
  depth = zeros(1, n);
  for iter = 1:n
    changed = false;
    for k = 1:numel(conns)
      a = find(strcmp(ids, conns{k}.from), 1);
      b = find(strcmp(ids, conns{k}.to), 1);
      if ~isempty(a) && ~isempty(b) && depth(b) < depth(a) + 1 && depth(a) + 1 <= n
        depth(b) = depth(a) + 1;
        changed = true;
      end
    end
    if ~changed
      break
    end
  end
  isInserted = false(1, n);
  isInserted([inserted.block]) = true;
  rows = zeros(1, max(depth) + 2);
  maxX = 80;
  for i = 1:n
    if placed(i)
      maxX = max(maxX, blocks{i}.x);
    end
  end
  for i = 1:n
    if placed(i) || isInserted(i)
      continue
    end
    type = blocks{i}.type;
    if haveGeometry
      if strcmp(type, 'labelSource')
        col = 0;
        x = 80;
      elseif any(strcmp(type, {'labelSink', 'toWorkspace'}))
        col = numel(rows) - 1;
        x = maxX + 260 + 160 * strcmp(type, 'toWorkspace');
      else
        col = 1;
        x = 80 + 150;
      end
    else
      col = depth(i) + 1;
      if strcmp(type, 'labelSource')
        col = 1;
      end
      x = 80 + (col - 1) * 220;
    end
    col = min(max(col, 1), numel(rows));
    blocks{i}.x = round(x);
    blocks{i}.y = 80 + rows(col) * 120;
    blocks{i}.rotation = 0;
    rows(col) = rows(col) + 1;
    placed(i) = true;
  end
  for k = 1:numel(inserted)
    i = inserted(k).block;
    a = find(strcmp(ids, inserted(k).from), 1);
    b = find(strcmp(ids, inserted(k).to), 1);
    if isempty(a) || isempty(b)
      blocks{i}.x = 80;
      blocks{i}.y = 80;
    else
      blocks{i}.x = round((blocks{a}.x + blocks{b}.x) / 2);
      blocks{i}.y = round((blocks{a}.y + blocks{b}.y) / 2) + 60;
    end
    blocks{i}.rotation = 0;
  end
end
%=============================================================================
% Model-level settings
%=============================================================================
function blk = blockAnnotation(blk, node)
  % Block settings written by NFlow on a component (annotation
  % org.nelson.nflow): the communication step of an FMU block.
  list = ssp_kids(ssp_kid(node, 'Annotations', 'ssd'), 'Annotation', 'ssc');
  for k = 1:numel(list)
    if ~strcmp(ssp_attr(list{k}, 'type'), 'org.nelson.nflow')
      continue
    end
    b = ssp_kid(list{k}, 'Block', 'urn:org.nelson.nflow:ssp');
    if isempty(b)
      continue
    end
    ts = str2double(ssp_attr(b, 'SampleTime', ''));
    if isfinite(ts) && ts > 0
      blk.params.SampleTime = ts;
    end
  end
end
%=============================================================================
function tf = hasFmuLoop(blocks, conns)
  % True when a cycle of connections goes through an FMU block, or through a
  % subsystem that holds one.
  tf = false;
  blocks = cellList(blocks);
  conns = cellList(conns);
  ids = cellfun(@(b) b.id, blocks, 'UniformOutput', false);
  n = numel(ids);
  adj = false(n, n);
  for k = 1:numel(conns)
    i = find(strcmp(ids, conns{k}.from), 1);
    j = find(strcmp(ids, conns{k}.to), 1);
    if ~isempty(i) && ~isempty(j)
      adj(i, j) = true;
    end
  end
  for s = 1:n
    if ~holdsFmu(blocks{s})
      continue
    end
    % Is s reachable from its own successors?
    seen = false(1, n);
    stack = find(adj(s, :));
    while ~isempty(stack)
      v = stack(end);
      stack(end) = [];
      if v == s
        tf = true;
        return
      end
      if ~seen(v)
        seen(v) = true;
        stack = [stack, find(adj(v, :) & ~seen)]; %#ok<AGROW>
      end
    end
  end
end
%=============================================================================
function tf = holdsFmu(b)
  tf = any(strcmp(b.type, {'fmu', 'fmuMe'}));
  if ~tf && strcmp(b.type, 'subsystem') && isfield(b.params, 'subsystem')
    inner = cellList(b.params.subsystem.blocks);
    for k = 1:numel(inner)
      if holdsFmu(inner{k})
        tf = true;
        return
      end
    end
  end
end
%=============================================================================
function c = cellList(v)
  if iscell(v)
    c = v;
  elseif isstruct(v)
    c = num2cell(v);
  else
    c = {};
  end
end
%=============================================================================
function d = applySimulationAnnotation(d, doc)
  % Simulation settings written by NFlow (annotation org.nelson.nflow).
  if ~isfield(doc, 'node') || isempty(doc.node)
    return
  end
  annotations = ssp_kid(doc.node, 'Annotations');
  list = ssp_kids(annotations, 'Annotation', 'ssc');
  for k = 1:numel(list)
    a = list{k};
    if ~strcmp(ssp_attr(a, 'type'), 'org.nelson.nflow')
      continue
    end
    sim = ssp_kid(a, 'Simulation', 'urn:org.nelson.nflow:ssp');
    if isempty(sim)
      continue
    end
    names = {'solver', 'sampleTime', 'relTol', 'absTol', 'maxStep', 'iterativeCoupling', ...
      'couplingMethod', 'couplingMaxIter', 'couplingTol'};
    for i = 1:numel(names)
      txt = ssp_attr(sim, names{i}, '');
      if isempty(txt)
        continue
      end
      if any(strcmp(names{i}, {'solver', 'couplingMethod'}))
        d.(names{i}) = txt;
      elseif strcmp(names{i}, 'iterativeCoupling')
        d.iterativeCoupling = any(strcmp(txt, {'true', '1'}));
      else
        v = str2double(txt);
        if isfinite(v)
          d.(names{i}) = v;
        end
      end
    end
  end
end
%=============================================================================
function tf = hasModelExchange(blocks)
  tf = false;
  for k = 1:numel(blocks)
    b = blocks{k};
    if strcmp(b.type, 'fmuMe')
      tf = true;
      return
    end
    if strcmp(b.type, 'subsystem') && isfield(b.params, 'subsystem')
      if hasModelExchange(b.params.subsystem.blocks)
        tf = true;
        return
      end
    end
  end
end
%=============================================================================
function list = enumTypes(enums)
  list = cell(1, numel(enums));
  for k = 1:numel(enums)
    items = enums(k).items;
    lit = cell(1, numel(items));
    for i = 1:numel(items)
      lit{i} = struct('name', items(i).name, 'value', items(i).value);
    end
    list{k} = struct('name', enums(k).name, 'description', enums(k).description, 'literals', {lit});
  end
end
%=============================================================================
% Helpers
%=============================================================================
function [id, used] = uniqueId(name, used)
  % Identifier for an SSP name, unique among the identifiers of its level.
  base = regexprep(name, '[^a-zA-Z0-9_]', '_');
  if isempty(base)
    base = 'block';
  end
  if ~isempty(regexp(base, '^[0-9]', 'once'))
    base = ['b_', base];
  end
  id = base;
  n = 1;
  while any(strcmpi(used, id))
    n = n + 1;
    id = sprintf('%s_%d', base, n);
  end
  used{end + 1} = id;
end
%=============================================================================
function name = variableName(name)
  name = regexprep(name, '[^a-zA-Z0-9_]', '_');
  if isempty(name) || ~isempty(regexp(name, '^[0-9_]', 'once'))
    name = ['v', name];
  end
end
%=============================================================================
function ctx = recordName(ctx, path, id)
  ctx.names(end + 1, :) = {path, id};
end
%=============================================================================
function list = nameTable(names)
  list = cell(1, size(names, 1));
  for k = 1:size(names, 1)
    list{k} = struct('ssp', names{k, 1}, 'id', names{k, 2});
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
function r = ternary(c, a, b)
  if c
    r = a;
  else
    r = b;
  end
end
%=============================================================================
function ctx = buildSourceFmu(file, path, ctx)
  % A component of a package that ships sources but no binary for this
  % platform is compiled in the copy next to the model; the files of a
  % description are left as they are.
  if isempty(ctx.baseDir) || strcmp(ctx.baseDir, ctx.loadedDir)
    return
  end
  a = strrep(file, '\', '/');
  b = strrep(ctx.baseDir, '\', '/');
  if ~strncmpi(a, b, numel(b))
    return
  end
  try
    [~, built] = NFlow.fmi.build(file, 'OnlyIfMissing', true);
    if built
      ctx = addDiag(ctx, 'info', 'fmuBuilt', ...
        sprintf('The component model was compiled from its sources: %s', file), path);
    end
  catch ex
    if strcmp(ex.identifier, 'Nelson:nflow_fmi:noSources')
      return
    end
    ctx = addDiag(ctx, 'warning', 'fmuBuildFailed', ...
      sprintf('The component model has no binary for this platform and its sources cannot be compiled: %s', ex.message), path);
  end
end
%=============================================================================
function p = rebase(p, fromDir, toDir)
  % Path p under fromDir, moved under toDir.
  if isempty(fromDir) || strcmp(fromDir, toDir)
    return
  end
  a = strrep(p, '\', '/');
  b = strrep(fromDir, '\', '/');
  if strncmpi(a, b, numel(b))
    p = fullfile(toDir, a(numel(b) + 1:end));
  end
end
%=============================================================================
function copyTree(src, dst)
  d = dir(src);
  for k = 1:numel(d)
    if any(strcmp(d(k).name, {'.', '..'}))
      continue
    end
    s = fullfile(src, d(k).name);
    t = fullfile(dst, d(k).name);
    if d(k).isdir
      mkdir(t);
      copyTree(s, t);
    else
      copyfile(s, t);
    end
  end
end
%=============================================================================
function m = jsonMap(names, values)
  % Object whose keys are not valid field names (FMU variable names).
  m = struct('nfsspmap__', {{names, values}});
end
%=============================================================================
function txt = encodeJson(d)
  keys = {};
  [d, keys] = replaceMaps(d, keys);
  txt = jsonencode(d);
  for k = numel(keys):-1:1
    txt = strrep(txt, sprintf('"nfsspkey%05d":', k), [jsonencode(keys{k}), ':']);
  end
end
%=============================================================================
function [v, keys] = replaceMaps(v, keys)
  if isstruct(v)
    if isscalar(v) && isfield(v, 'nfsspmap__') && numel(fieldnames(v)) == 1
      names = v.nfsspmap__{1};
      values = v.nfsspmap__{2};
      s = struct();
      for k = 1:numel(names)
        keys{end + 1} = names{k}; %#ok<AGROW>
        s.(sprintf('nfsspkey%05d', numel(keys))) = values{k};
      end
      v = s;
      return
    end
    f = fieldnames(v);
    for i = 1:numel(v)
      for k = 1:numel(f)
        [v(i).(f{k}), keys] = replaceMaps(v(i).(f{k}), keys);
      end
    end
  elseif iscell(v)
    for i = 1:numel(v)
      [v{i}, keys] = replaceMaps(v{i}, keys);
    end
  end
end
%=============================================================================
function m = preservedContent(m, doc)
  % What the model does not represent but an export writes back: the unit
  % definitions, the attributes of the description and its annotations.
  units = cell(1, numel(doc.units));
  for k = 1:numel(doc.units)
    units{k} = struct('name', doc.units(k).name, 'description', doc.units(k).description, ...
      'baseUnit', doc.units(k).baseUnit);
  end
  if ~isempty(units)
    m.units = units;
  end
  attrs = {};
  skip = {'version', 'name', 'generationTool', 'generationDateAndTime'};
  if isfield(doc, 'attributes') && iscell(doc.attributes)
    for k = 1:size(doc.attributes, 1)
      name = doc.attributes{k, 1};
      if ~any(strcmp(name, skip)) && ~startsWith(name, 'xmlns')
        attrs{end + 1} = struct('name', name, 'value', doc.attributes{k, 2}); %#ok<AGROW>
      end
    end
  end
  if ~isempty(attrs)
    m.attributes = attrs;
  end
  texts = annotationTexts(ssp_kid(doc.node, 'Annotations', 'ssd'));
  if ~isempty(texts)
    m.annotations = texts;
  end
  if doc.defaultExperiment.present
    texts = annotationTexts(ssp_kid(doc.defaultExperiment.node, 'Annotations', 'ssd'));
    if ~isempty(texts)
      m.experimentAnnotations = texts;
    end
  end
end
%=============================================================================
function m = metaDataContent(m, doc, docDir, destination)
  % The MetaData and Signature elements of the description and of its root
  % system, written back by an export. The files they refer to are recorded
  % relative to the model folder.
  [texts, files] = metaDataTexts(doc.node, docDir, destination, {});
  if ~isempty(texts)
    m.metaData = texts;
  end
  [texts, files] = metaDataTexts(doc.system.node, docDir, destination, files);
  if ~isempty(texts)
    m.systemMetaData = texts;
  end
  if ~isempty(files)
    m.metaDataFiles = files;
  end
end
%=============================================================================
function [texts, files] = metaDataTexts(node, docDir, destination, files)
  texts = {};
  if isempty(node)
    return
  end
  list = [ssp_kids(node, 'MetaData', 'ssc'), ssp_kids(node, 'Signature', 'ssc')];
  for k = 1:numel(list)
    txt = __nflow_ssp_xmlwrite__(list{k});
    txt = strtrim(regexprep(txt, '^<\?xml[^>]*\?>', ''));
    texts{end + 1} = txt; %#ok<AGROW>
    srcs = regexp(txt, '\ssource="([^"]*)"', 'tokens');
    for i = 1:numel(srcs)
      rel = srcs{i}{1};
      if isempty(rel) || ~isempty(regexp(rel, '^[A-Za-z][A-Za-z0-9+.-]*:', 'once')) || startsWith(rel, '/')
        continue
      end
      file = fullfile(docDir, strrep(rel, '/', filesep));
      if ~isfile(file)
        continue
      end
      files{end + 1} = struct('source', rel, 'path', relativePath(file, destination)); %#ok<AGROW>
    end
  end
end
%=============================================================================
function r = relativePath(file, folder)
  a = strrep(file, '\', '/');
  b = [strrep(folder, '\', '/'), '/'];
  if strncmpi(a, b, numel(b))
    r = a(numel(b) + 1:end);
  else
    r = a;
  end
end
%=============================================================================
function texts = annotationTexts(annotations)
  texts = {};
  list = ssp_kids(annotations, 'Annotation', 'ssc');
  for k = 1:numel(list)
    if strcmp(ssp_attr(list{k}, 'type'), 'org.nelson.nflow')
      continue
    end
    txt = __nflow_ssp_xmlwrite__(list{k});
    txt = strtrim(regexprep(txt, '^<\?xml[^>]*\?>', ''));
    texts{end + 1} = txt; %#ok<AGROW>
  end
end
%=============================================================================
function [nflowPath, report, used] = importEmbedded(pkg, doc, baseDir, destination, opts, filename)
  % A package written by NFlow.ssp.export carries the model it was made from under
  % extra/org.nelson.nflow/. That model is given back when the package still
  % describes the same structure; otherwise the description is imported.
  nflowPath = '';
  report = struct('level', {}, 'code', {}, 'message', {}, 'where', {});
  used = false;
  manifestFile = fullfile(baseDir, 'extra', 'org.nelson.nflow', 'manifest.json');
  if ~isfile(manifestFile)
    return
  end
  try
    manifest = jsondecode(fileread(manifestFile));
    sig = manifest.signature;
    hits = {['extra/org.nelson.nflow/', manifest.model]};
    txt = fileread(fullfile(baseDir, 'extra', 'org.nelson.nflow', manifest.model));
    jsondecode(txt);
  catch
    report = ssp_diag(report, 'warning', 'invalidEmbeddedModel', ...
      'The embedded model cannot be read: the description is imported.', 'extra/org.nelson.nflow/manifest.json');
    return
  end
  if ~strcmp(sig, ssp_signature(doc))
    report = ssp_diag(report, 'info', 'embeddedModelOutdated', ...
      'The package structure differs from its embedded model: the description is imported.', hits{1});
    return
  end
  % Package paths of the component models become paths in the copied package.
  root = strrep(baseDir, '\', '/');
  if ~endsWith(root, '/')
    root = [root, '/'];
  end
  token = jsonencode('nflow-ssp-resource:/');
  token = token(2:end - 1);
  target = jsonencode(root);
  target = target(2:end - 1);
  txt = strrep(txt, token, target);
  nflowPath = fullfile(destination, [opts.name, '.nflow']);
  fid = fopen(nflowPath, 'wt');
  if fid < 0
    error('Nelson:nflow_ssp:cannotWrite', 'Cannot write %s', nflowPath);
  end
  fwrite(fid, txt);
  fclose(fid);
  report = ssp_diag(report, 'info', 'embeddedModel', ...
    sprintf('The model embedded by the export is used (%s).', hits{1}), filename);
  used = true;
end
%=============================================================================
function printReport(report)
  bad = report(ismember({report.level}, {'warning', 'error'}));
  for k = 1:numel(bad)
    fprintf('NFlow.ssp.import %s: %s (%s)\n', bad(k).level, bad(k).message, bad(k).where);
  end
end
%=============================================================================
