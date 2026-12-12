%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef BuildOptions
  properties
    AppFile = ''
    ExecutableName = ''
    ExecutableIcon = ''
    ExecutableVersion = '1.0.0.0'
    OutputDir = ''
    AdditionalFiles = {}
    AutoDetectDataFiles = true
    CustomHelpTextFile = ''
    EmbedArchive = true
    Mode = 'auto'
    NoConsole = false
    RuntimeMode = 'bundled'
    RuntimeLogFile = ''
    SupportPackages = {'autodetect'}
    TreatInputsAsNumeric = false
    Verbose = false
  end
  methods
    function obj = BuildOptions(entry, varargin)
      narginchk(1, Inf);
      obj.AppFile = entry;
      [~, name] = fileparts(obj.AppFile);
      obj.ExecutableName = name;
      pairs = nelson.compiler.internal.optionPairs(properties(obj), varargin, true);
      for k = 1:2:numel(pairs)
        obj.(pairs{k}) = pairs{k + 1};
      end
      if isempty(obj.OutputDir)
        obj.OutputDir = [obj.ExecutableName, 'standaloneApplication'];
      end
    end

    function obj = set.AppFile(obj, value)
      obj.AppFile = nelson.compiler.internal.optionValue('AppFile', value);
    end
    function obj = set.ExecutableName(obj, value)
      obj.ExecutableName = nelson.compiler.internal.optionValue('ExecutableName', value);
    end
    function obj = set.ExecutableIcon(obj, value)
      obj.ExecutableIcon = nelson.compiler.internal.optionValue('ExecutableIcon', value);
    end
    function obj = set.ExecutableVersion(obj, value)
      obj.ExecutableVersion = nelson.compiler.internal.optionValue('ExecutableVersion', value);
    end
    function obj = set.OutputDir(obj, value)
      obj.OutputDir = nelson.compiler.internal.optionValue('OutputDir', value);
    end
    function obj = set.AdditionalFiles(obj, value)
      obj.AdditionalFiles = nelson.compiler.internal.optionValue('AdditionalFiles', value);
    end
    function obj = set.AutoDetectDataFiles(obj, value)
      obj.AutoDetectDataFiles = nelson.compiler.internal.optionValue('AutoDetectDataFiles', value);
    end
    function obj = set.CustomHelpTextFile(obj, value)
      obj.CustomHelpTextFile = nelson.compiler.internal.optionValue('CustomHelpTextFile', value);
    end
    function obj = set.EmbedArchive(obj, value)
      obj.EmbedArchive = nelson.compiler.internal.optionValue('EmbedArchive', value);
    end
    function obj = set.Mode(obj, value)
      obj.Mode = nelson.compiler.internal.optionValue('Mode', value);
    end
    function obj = set.NoConsole(obj, value)
      obj.NoConsole = nelson.compiler.internal.optionValue('NoConsole', value);
    end
    function obj = set.RuntimeMode(obj, value)
      obj.RuntimeMode = nelson.compiler.internal.optionValue('RuntimeMode', value);
    end
    function obj = set.RuntimeLogFile(obj, value)
      obj.RuntimeLogFile = nelson.compiler.internal.optionValue('RuntimeLogFile', value);
    end
    function obj = set.Verbose(obj, value)
      obj.Verbose = nelson.compiler.internal.optionValue('Verbose', value);
    end
    function obj = set.TreatInputsAsNumeric(obj, value)
      obj.TreatInputsAsNumeric = nelson.compiler.internal.optionValue('TreatInputsAsNumeric', value);
    end
    function obj = set.SupportPackages(obj, value)
      obj.SupportPackages = nelson.compiler.internal.optionValue('SupportPackages', value);
    end
    function result = struct(obj)
      if ~isscalar(obj)
        error('Nelson:nelsonc:options', 'Build options must be scalar.');
      end
      result = struct();
      names = properties(obj);
      for k = 1:numel(names)
        result.(names{k}) = obj.(names{k});
      end
    end
  end
end
