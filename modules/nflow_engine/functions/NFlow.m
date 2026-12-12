%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef NFlow
  % NFlow  Namespace for the nflow programmatic model API.
  methods (Static)
    function connection = connectBlocks(src, dst, varargin)
      % NFlow.connectBlocks  Connect the first free ports of two blocks.
      %   connection = NFlow.connectBlocks(src, dst)
      %   connection = NFlow.connectBlocks(src, dst, 'RoutingStyle', style)
      connection = nelson.nflow.internal.connectBlocks(src, dst, varargin{:});
    end

    function paths = addlibrarypath(folder)
      % NFlow.addlibrarypath  Add an nflow block library search path.
      %   NFlow.addlibrarypath(folder)
      %   paths = NFlow.addlibrarypath(folder)
      %
      %   folder is a directory that holds one or more library sub-folders,
      %   each with a library.json and its native library. The folder is added
      %   to the search paths and scanned, so its blocks become available to
      %   sim, code generation and the editor without restarting Nelson.
      %
      %   With an output, paths is the updated list of search paths (a cell
      %   array of char).
      narginchk(1, 1);
      if nargout == 0
        nelson.nflow.internal.addlibrarypath(folder);
      else
        paths = nelson.nflow.internal.addlibrarypath(folder);
      end
    end

    function paths = librarypaths()
      % NFlow.librarypaths  Return the nflow block library search paths.
      %   paths = NFlow.librarypaths()
      paths = nelson.nflow.internal.librarypaths();
    end

    function paths = rmlibrarypath(folder)
      % NFlow.rmlibrarypath  Remove an nflow block library search path.
      %   NFlow.rmlibrarypath(folder)
      %   paths = NFlow.rmlibrarypath(folder)
      %
      %   With an output, paths is the updated list of search paths.
      narginchk(1, 1);
      if nargout == 0
        nelson.nflow.internal.rmlibrarypath(folder);
      else
        paths = nelson.nflow.internal.rmlibrarypath(folder);
      end
    end

    function extension = registerImporter(extension, handler, varargin)
      % NFlow.registerImporter  Register a model importer for a file extension.
      %   NFlow.registerImporter(ext, @handler)
      %   NFlow.registerImporter(ext, @handler, 'Description', d, 'Module', m)
      %   ext = NFlow.registerImporter(...)
      %
      %   ext is a file extension ('.xyz' or 'xyz', case ignored). handler is a
      %   handle to a named function, or its name, called as
      %     [nflowFile, report] = handler(srcFile, options)
      %   where options.Destination is the folder where the .nflow model is to
      %   be written. open_system, load_system, uiopen, the file associations
      %   and the editor's Import menu then open such files through the
      %   importer. Registering an extension again replaces its importer.
      narginchk(2, 6);
      name = NFlow.importerHandlerName(handler);
      description = '';
      module = '';
      if mod(numel(varargin), 2) ~= 0
        error('Nelson:nflow_engine:importerArgument:nameValuePairs', ...
          'Options must be name-value pairs: ''Description'' and ''Module''.');
      end
      for k = 1:2:numel(varargin)
        key = varargin{k};
        if ~(ischar(key) || (isstring(key) && isscalar(key)))
          error('Nelson:nflow_engine:importerArgument:optionNameText', 'Option names must be texts.');
        end
        switch lower(char(key))
          case 'description'
            description = char(varargin{k + 1});
          case 'module'
            module = char(varargin{k + 1});
          otherwise
            error('Nelson:nflow_engine:importerArgument:unknownOption', ...
              'Unknown option ''%s''. Options are ''Description'' and ''Module''.', char(key));
        end
      end
      extension = nelson.nflow.internal.registerImporter(extension, name, description, module);
    end

    function list = importers()
      % NFlow.importers  The registered model importers.
      %   list = NFlow.importers()
      %
      %   list is a struct array with fields extension, handler (a function
      %   name), description and module, sorted by extension.
      c = nelson.nflow.internal.importers();
      list = struct('extension', c(:, 1), 'handler', c(:, 2), ...
        'description', c(:, 3), 'module', c(:, 4));
    end

    function tf = unregisterImporter(extension)
      % NFlow.unregisterImporter  Remove the importer of a file extension.
      %   NFlow.unregisterImporter(ext)
      %   tf = NFlow.unregisterImporter(ext)
      %
      %   tf is true when an importer was removed.
      narginchk(1, 1);
      tf = nelson.nflow.internal.unregisterImporter(extension);
    end

    function name = importerHandlerName(handler)
      % IMPORTERHANDLERNAME  The function name of an importer handler.
      if ischar(handler) || (isstring(handler) && isscalar(handler))
        name = strtrim(char(handler));
      elseif isa(handler, 'function_handle')
        name = func2str(handler);
        if strncmp(name, '@', 1)
          name = name(2:end);
        end
      else
        name = '';
      end
      if isempty(name) || ~isempty(regexp(name, '[^A-Za-z0-9_.]', 'once'))
        error('Nelson:nflow_engine:importerArgument:handler', ...
          'The importer must be a handle to a named function or its name.');
      end
    end

    function figures = plotScopes(out)
      % NFlow.plotScopes  Open one figure per scope of a simulation result.
      %   figures = NFlow.plotScopes(out)
      %
      %   out is the structure returned by sim(). Every logged signal in
      %   out.logsout is drawn in its own figure, one line per channel. Handy
      %   as a model StopFcn, e.g. set the model's StopFcn to
      %   'NFlow.plotScopes(out)' to pop the traces up when the run stops.
      narginchk(1, 1);
      figures = [];
      if ~isstruct(out) || ~isfield(out, 'logsout')
        return
      end
      logs = out.logsout;
      for k = 1:numel(logs)
        values = logs(k).values;
        if isempty(values)
          continue
        end
        t = logs(k).time(:);
        if isempty(t) || numel(t) ~= size(values, 1)
          t = (1:size(values, 1))';
        end
        f = figure();
        plot(t, values, 'LineWidth', 1.4);
        grid('on');
        xlabel('t (s)');
        ylabel('signal');
        title(['scope: ', logs(k).name]);
        channels = size(values, 2);
        legendLabels = cell(1, channels);
        for j = 1:channels
          legendLabels{j} = sprintf('in %d', j);
        end
        legend(legendLabels, 'Location', 'best');
        figures(end + 1) = f; %#ok<NLS0039>
      end
      % Force a paint so a figure opened from a Run StopFcn is shown on screen,
      % not just created and left unpainted when the callback runs reentrantly.
      if ~isempty(figures)
        drawnow();
      end
    end

    function fmuPath = exportfmu(modelFile, destinationDirectory)
      % NFlow.exportfmu  Export a model as an FMI 3.0 Co-Simulation source FMU.
      %   fmuPath = NFlow.exportfmu(modelFile)
      %   fmuPath = NFlow.exportfmu(modelFile, destinationDirectory)
      %
      %   Generates the model to C, wraps it with an FMI 3.0 Co-Simulation
      %   interface, and packages modelDescription.xml + the C sources into a
      %   <model>.fmu archive. Returns the full path to the .fmu.
      %
      %   Only Float64 signals are supported at the FMU boundary; conditional-
      %   execution and FMU / nelsonFunction blocks are rejected.
      narginchk(1, 2);
      if ~ischar(modelFile) && ~(isstring(modelFile) && isscalar(modelFile))
        error('Nelson:nflow_engine:invalidArgument:firstArgumentANflowModelFile', ...
          'First argument must be a .nflow model file path.');
      end
      modelFile = char(modelFile);
      if ~isfile(modelFile)
        error('Nelson:nflow_engine:modelFileNotFound', 'The model file does not exist: %s', modelFile);
      end
      if nargin < 2 || isempty(destinationDirectory)
        destinationDirectory = fileparts(modelFile);
        if isempty(destinationDirectory)
          destinationDirectory = pwd();
        end
      end
      destinationDirectory = char(destinationDirectory);
      if ~isdir(destinationDirectory)
        mkdir(destinationDirectory);
      end
      if ispc()
        try
          loadcompilerconf();
        catch
        end
      end
      % Stage the FMU tree (modelDescription.xml + sources/) in a temp directory.
      staging = tempname();
      mkdir(staging);
      % When the FMI 3.0 headers are available (nflow_fmi module) and a C
      % toolchain is present, the sources are also compiled to a platform binary
      % under binaries/<platform>/; otherwise a source-only FMU is produced.
      fmiInclude = '';
      try
        % Prefer the shipped copy (installed with the module); fall back to the
        % vendored fmi4c sources in a development tree.
        candidates = {[modulepath('nflow_fmi'), '/resources/fmi3'], ...
          [modulepath('nflow_fmi'), '/src/fmi4c/3rdparty/fmi']};
        for ci = 1:numel(candidates)
          if isdir(candidates{ci})
            fmiInclude = candidates{ci};
            break;
          end
        end
      catch
      end
      modelName = nelson.nflow.internal.exportFmuSources(modelFile, staging, fmiInclude);
      fmuPath = fullfile(destinationDirectory, [modelName, '.fmu']);
      if isfile(fmuPath)
        delete(fmuPath);
      end
      % A .fmu is a zip whose root holds modelDescription.xml and sources/ (and
      % binaries/ when the binary was built). Pass absolute staged files with a
      % trailing-separator root so the archive entries are relative to the
      % staging directory (no staging prefix).
      files = {fullfile(staging, 'modelDescription.xml'), fullfile(staging, 'sources')};
      binDir = fullfile(staging, 'binaries');
      if isdir(binDir)
        files{end + 1} = binDir;
      end
      zip(fmuPath, files, [staging, filesep]);
    end

    function varargout = validate(model)
      % NFlow.validate  Check a model against the nflow-3 format.
      %   NFlow.validate(model)
      %   tf = NFlow.validate(model)
      %   [tf, diagnostics] = NFlow.validate(model)
      %
      %   model is a .nflow file, a loaded system (name or handle) or a
      %   structure holding a model document. The document is checked
      %   against the nflow-3 JSON Schema, then for the structure of every
      %   diagram level (unique block ids, wires naming existing blocks and
      %   ports, Goto/From tags). diagnostics is a struct array with fields
      %   path (a JSON pointer, '' for the whole document) and message.
      %   Without an output, the diagnostics are displayed.
      narginchk(1, 1);
      nargoutchk(0, 2);
      [text, label] = NFlow.validateText(model);
      schemaFile = fullfile(modulepath('nflow_engine'), 'resources', 'schema', 'nflow-3.schema.json');
      found = jsondecode(nelson.nflow.internal.validate(text, fileread(schemaFile)));
      [tf, diagnostics] = NFlow.diagnosticsOf(found);
      if nargout == 0
        NFlow.displayDiagnostics(label, 'nflow-3 model', diagnostics);
      else
        varargout{1} = tf;
        if nargout > 1
          varargout{2} = diagnostics;
        end
      end
    end

    function varargout = validateLibrary(library)
      % NFlow.validateLibrary  Check a block library manifest against the nflow-3 format.
      %   NFlow.validateLibrary(library)
      %   tf = NFlow.validateLibrary(library)
      %   [tf, diagnostics] = NFlow.validateLibrary(library)
      %
      %   library is a library.json file, the folder that holds it, or a
      %   structure holding a manifest. The manifest is checked against the
      %   nflow-3 library JSON Schema, then for what a schema cannot express:
      %   block types unique in the library, port and pin names unique in
      %   their block, physical pins exactly on the acausal blocks, and each
      %   default parameter value of the kind its paramSpecs declare.
      %   diagnostics is a struct array with fields path (a JSON pointer, ''
      %   for the whole manifest) and message. Without an output, the
      %   diagnostics are displayed.
      narginchk(1, 1);
      nargoutchk(0, 2);
      [text, label] = NFlow.libraryText(library);
      schemaFile = fullfile(modulepath('nflow_engine'), 'resources', 'schema', 'nflow-3.library.schema.json');
      found = jsondecode(nelson.nflow.internal.validateLibrary(text, fileread(schemaFile)));
      [tf, diagnostics] = NFlow.diagnosticsOf(found);
      if nargout == 0
        NFlow.displayDiagnostics(label, 'nflow-3 block library', diagnostics);
      else
        varargout{1} = tf;
        if nargout > 1
          varargout{2} = diagnostics;
        end
      end
    end

    function [tf, diagnostics] = diagnosticsOf(found)
      % DIAGNOSTICSOF  The findings of a validation builtin (decoded JSON) as a
      % struct array with fields path and message, and whether there is none.
      diagnostics = struct('path', cell(0, 1), 'message', cell(0, 1));
      for k = 1:numel(found)
        f = NFlow.cellOrArrayElement(found, k);
        diagnostics(end + 1, 1) = struct('path', char(f.path), 'message', char(f.message));
      end
      tf = isempty(diagnostics);
    end

    function displayDiagnostics(label, what, diagnostics)
      % DISPLAYDIAGNOSTICS  Display the result of a validation, one problem
      % per line as path: message.
      if isempty(diagnostics)
        fprintf('%s: valid %s.\n', label, what);
        return
      end
      fprintf('%s: %d problem(s).\n', label, numel(diagnostics));
      for k = 1:numel(diagnostics)
        where = diagnostics(k).path;
        if isempty(where)
          where = '/';
        end
        fprintf('  %s: %s\n', where, diagnostics(k).message);
      end
    end

    function [text, label] = libraryText(library)
      % LIBRARYTEXT  The JSON text of a library manifest for
      % NFlow.validateLibrary, and a label for messages.
      if isstruct(library)
        text = jsonencode(library);
        label = 'library';
        return
      end
      if ~(ischar(library) || (isstring(library) && isscalar(library)))
        error('Nelson:nflow_engine:validateLibrary:libraryArgument', ...
          'library must be a library.json file, the folder that holds it, or a structure.');
      end
      name = char(library);
      if isfolder(name)
        name = fullfile(name, 'library.json');
      end
      if ~isfile(name)
        error('Nelson:nflow_engine:libraryNotFound', ...
          '''%s'' is not a library.json file nor a folder that holds one.', char(library));
      end
      text = NFlow.withoutByteOrderMark(fileread(name));
      label = name;
    end

    function text = withoutByteOrderMark(text)
      % WITHOUTBYTEORDERMARK  A UTF-8 byte order mark, decoded or not, is not
      % part of the JSON.
      if ~isempty(text) && double(text(1)) == 65279
        text = text(2:end);
      elseif numel(text) >= 3 && isequal(double(text(1:3)), [239, 187, 191])
        text = text(4:end);
      end
    end

    function [text, label] = validateText(model)
      % VALIDATETEXT  The JSON text of a model for NFlow.validate, and a label
      % for messages.
      if isstruct(model)
        text = jsonencode(model);
        label = 'model';
        return
      end
      if isnumeric(model) && isscalar(model)
        text = nelson.nflow.internal.modelJson(model);
        label = getfullname(model);
        return
      end
      if ~(ischar(model) || (isstring(model) && isscalar(model)))
        error('Nelson:nflow_engine:validate:modelArgument', ...
          'model must be a .nflow file, a loaded system or a structure.');
      end
      name = char(model);
      if isfile(name)
        text = NFlow.withoutByteOrderMark(fileread(name));
        label = name;
        return
      end
      if bdIsLoaded(name)
        text = nelson.nflow.internal.modelJson(name);
        label = name;
        return
      end
      error('Nelson:nflow_engine:modelNotFound:unloadedFile', ...
        'Model ''%s'' is not an existing file nor a loaded system.', name);
    end

    function el = cellOrArrayElement(container, k)
      % CELLORARRAYELEMENT  Element k of a jsondecode result that may be a cell
      % array (heterogeneous structs) or a struct array (homogeneous).
      if iscell(container)
        el = container{k};
      else
        el = container(k);
      end
    end

  end
end
%=============================================================================
