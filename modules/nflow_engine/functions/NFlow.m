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
      connection = __nflow_connectBlocks__(src, dst, varargin{:});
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
        __nflow_addlibrarypath__(folder);
      else
        paths = __nflow_addlibrarypath__(folder);
      end
    end

    function paths = librarypaths()
      % NFlow.librarypaths  Return the nflow block library search paths.
      %   paths = NFlow.librarypaths()
      paths = __nflow_librarypaths__();
    end

    function paths = rmlibrarypath(folder)
      % NFlow.rmlibrarypath  Remove an nflow block library search path.
      %   NFlow.rmlibrarypath(folder)
      %   paths = NFlow.rmlibrarypath(folder)
      %
      %   With an output, paths is the updated list of search paths.
      narginchk(1, 1);
      if nargout == 0
        __nflow_rmlibrarypath__(folder);
      else
        paths = __nflow_rmlibrarypath__(folder);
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
      modelName = __nflow_export_fmu_sources__(modelFile, staging, fmiInclude);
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
