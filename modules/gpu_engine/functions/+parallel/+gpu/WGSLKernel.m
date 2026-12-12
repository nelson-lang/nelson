%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef WGSLKernel < handle
  % A compute kernel written in WGSL, run on gpuArray arguments with feval.
  % k = parallel.gpu.WGSLKernel(source, entryPoint); [out1, ...] = feval(k, in1, in2, ...)
  % Argument n is the storage binding n-1 of group 0. A binding declared read_write is an output:
  % it starts as a copy of its argument and is returned; the arguments are never modified.
  % A uniform binding of group 0 is a constant: setConstantMemory(k, name, value) gives its value.
  properties (SetAccess = private)
    EntryPoint
    MaxThreadsPerBlock
    MaxNumLHSArguments
    NumRHSArguments
    ArgumentTypes
    Source
  end

  properties
    % threads of one workgroup [x y z]: the @workgroup_size of the entry point, which feval
    % rewrites when it is changed
    ThreadBlockSize
    % workgroups to run [x y z]; empty: one thread for every element of the first argument
    GridSize = []
  end

  properties (Access = private)
    ConstantNames
    ConstantValues
    BlockLimits
    SourceBlockSize
    AttributeStart
    AttributeEnd
    RunSource
  end

  methods
    function obj = WGSLKernel(source, entryPoint)
      narginchk(1, 2);
      if ~(ischar(source) || isstring(source)) || (nargin > 1 && ~(ischar(entryPoint) || isstring(entryPoint)))
        error('Nelson:WGSLKernel:invalidArgument', 'WGSLKernel: the source and the entry point must be text.');
      end
      source = char(source);
      % a file name ending in .wgsl gives the source
      if size(source, 1) == 1 && ~contains(source, newline) && endsWith(source, '.wgsl', 'IgnoreCase', true)
        if ~isfile(source)
          error('Nelson:WGSLKernel:fileNotFound', 'WGSLKernel: file not found: %s', source);
        end
        source = fileread(source);
      end
      if nargin < 2
        names = regexp(source, '@compute[^{]*?\<fn\s+(\w+)\s*\(', 'tokens');
        if numel(names) ~= 1
          error('Nelson:WGSLKernel:entryPointExpected', ...
            'WGSLKernel: the source has %d compute entry points; give the one to run.', numel(names));
        end
        entryPoint = names{1}{1};
      end
      entryPoint = char(entryPoint);
      [readWrite, constantNames] = nelson.gpu.internal.kernelCompile(source, entryPoint);
      pattern = ['@workgroup_size\(\s*(\d+)\s*(?:,\s*(\d+))?\s*(?:,\s*(\d+))?\s*\)' ...
        '(?:\s*@\w+(?:\([^)]*\))?)*\s*fn\s+' regexptranslate('escape', entryPoint) '\s*\('];
      [tokens, first] = regexp(source, pattern, 'tokens', 'start', 'once');
      if isempty(tokens)
        error('Nelson:WGSLKernel:noWorkgroupSize', ...
          'WGSLKernel: a literal @workgroup_size(...) is expected on the entry point ''%s''.', entryPoint);
      end
      blockSize = ones(1, 3);
      for k = 1:numel(tokens)
        if ~isempty(tokens{k})
          blockSize(k) = str2double(tokens{k});
        end
      end
      [attributeStart, attributeEnd] = regexp(source(first:end), '@workgroup_size\([^)]*\)', 'start', 'end', 'once');
      device = gpuDevice();
      obj.BlockLimits = device.MaxThreadBlockSize;
      obj.MaxThreadsPerBlock = device.MaxThreadsPerBlock;
      obj.Source = source;
      obj.EntryPoint = entryPoint;
      obj.ConstantNames = constantNames;
      obj.ConstantValues = cell(1, numel(constantNames));
      obj.NumRHSArguments = numel(readWrite);
      obj.MaxNumLHSArguments = sum(readWrite);
      types = cell(1, numel(readWrite));
      for k = 1:numel(readWrite)
        if readWrite(k)
          types{k} = 'inout single vector';
        else
          types{k} = 'in single vector';
        end
      end
      obj.ArgumentTypes = types;
      obj.SourceBlockSize = blockSize;
      obj.AttributeStart = first + attributeStart - 1;
      obj.AttributeEnd = first + attributeEnd - 1;
      obj.RunSource = source;
      obj.ThreadBlockSize = blockSize;
    end

    function set.ThreadBlockSize(obj, value)
      if ~(isnumeric(value) && isreal(value) && numel(value) >= 1 && numel(value) <= 3 ...
          && all(value >= 1) && all(value == fix(value)))
        error('Nelson:WGSLKernel:invalidThreadBlockSize', ...
          'WGSLKernel: ThreadBlockSize must hold one to three positive integers.');
      end
      value = [double(value(:).'), ones(1, 3 - numel(value))];
      if any(value > obj.BlockLimits) || prod(value) > obj.MaxThreadsPerBlock
        error('Nelson:WGSLKernel:threadBlockTooLarge', ...
          'WGSLKernel: ThreadBlockSize exceeds the device limits (%d threads, [%d %d %d]).', ...
          obj.MaxThreadsPerBlock, obj.BlockLimits(1), obj.BlockLimits(2), obj.BlockLimits(3));
      end
      obj.ThreadBlockSize = value;
      if isequal(value, obj.SourceBlockSize)
        obj.RunSource = obj.Source;
      else
        attribute = sprintf('@workgroup_size(%du, %du, %du)', value(1), value(2), value(3));
        obj.RunSource = [obj.Source(1:obj.AttributeStart - 1), attribute, obj.Source(obj.AttributeEnd + 1:end)];
      end
    end

    function set.GridSize(obj, value)
      if ~isempty(value) && ~(isnumeric(value) && isreal(value) && numel(value) >= 1 ...
          && numel(value) <= 3 && all(value >= 1) && all(value == fix(value)))
        error('Nelson:WGSLKernel:invalidGridSize', 'WGSLKernel: GridSize must hold one to three positive integers.');
      end
      if isempty(value)
        obj.GridSize = [];
      else
        obj.GridSize = [double(value(:).'), ones(1, 3 - numel(value))];
      end
    end

    function setConstantMemory(obj, varargin)
      % setConstantMemory(k, name, value, name2, value2, ...): the value of the uniform bindings
      % called name; it is used by every following feval
      if isempty(varargin) || mod(numel(varargin), 2) ~= 0
        error('Nelson:WGSLKernel:invalidConstant:nameValuePairs', ...
          'WGSLKernel: setConstantMemory expects name and value pairs.');
      end
      for p = 1:2:numel(varargin)
        name = varargin{p};
        value = varargin{p + 1};
        if ~(ischar(name) || isstring(name))
          error('Nelson:WGSLKernel:invalidConstant:nameText', 'WGSLKernel: a constant name must be text.');
        end
        index = find(strcmp(obj.ConstantNames, char(name)), 1);
        if isempty(index)
          error('Nelson:WGSLKernel:unknownConstant', ...
            'WGSLKernel: the kernel has no uniform binding called ''%s''.', char(name));
        end
        if isgpuarray(value)
          value = gather(value);
        end
        if ~((isnumeric(value) || islogical(value)) && isreal(value) && ~issparse(value)) ...
            || ~any(strcmp(class(value), {'single', 'double', 'int32', 'uint32', 'logical'}))
          error('Nelson:WGSLKernel:invalidConstant:supportedValueClass', ...
            'WGSLKernel: a constant holds real single, double, int32, uint32 or logical values.');
        end
        obj.ConstantValues{index} = value;
      end
    end

    function varargout = feval(obj, varargin)
      grid = obj.GridSize;
      if isempty(grid)
        if isempty(varargin)
          error('Nelson:WGSLKernel:argumentCount', 'WGSLKernel: at least one argument is expected.');
        end
        grid = [max(1, ceil(numel(varargin{1}) / prod(obj.ThreadBlockSize))), 1, 1];
      end
      if nargout > obj.MaxNumLHSArguments
        error('Nelson:WGSLKernel:tooManyOutputs', ...
          'WGSLKernel: %d outputs requested, the kernel returns %d.', nargout, obj.MaxNumLHSArguments);
      end
      outputs = cell(1, obj.MaxNumLHSArguments);
      constants = cell(1, 2 * numel(obj.ConstantNames));
      for c = 1:numel(obj.ConstantNames)
        if isempty(obj.ConstantValues{c})
          error('Nelson:WGSLKernel:constantNotSet', ...
            'WGSLKernel: the constant ''%s'' has no value: set it with setConstantMemory.', obj.ConstantNames{c});
        end
        constants{2 * c - 1} = obj.ConstantNames{c};
        constants{2 * c} = obj.ConstantValues{c};
      end
      [outputs{:}] = nelson.gpu.internal.kernelRun(obj.RunSource, obj.EntryPoint, grid(1), grid(2), grid(3), ...
        constants, varargin{:});
      varargout = outputs(1:max(nargout, 1));
    end
  end
end
%=============================================================================
