%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Run an external program and stream its standard input and output.
classdef Process < handle
  properties (Dependent)
    Command
    Arguments
    WorkingDirectory
    ProcessId
    Running
    ExitCode
    BytesAvailable
  end

  properties (Hidden, Access = private)
    NativeHandle
  end

  methods
    function obj = Process(command, varargin)
      narginchk(1, inf);
      obj.NativeHandle = nelson.os.internal.process('open', command, varargin{:});
    end

    function delete(obj)
      if ~isempty(obj.NativeHandle)
        nelson.os.internal.process('delete', obj.NativeHandle);
      end
    end

    function write(obj, data)
      nelson.os.internal.process('write', obj.NativeHandle, data);
    end

    function out = read(obj)
      out = nelson.os.internal.process('read', obj.NativeHandle);
    end

    function out = readline(obj)
      out = nelson.os.internal.process('readline', obj.NativeHandle);
    end

    function out = stderr(obj)
      out = nelson.os.internal.process('stderr', obj.NativeHandle);
    end

    function close(obj)
      nelson.os.internal.process('close', obj.NativeHandle);
    end

    function wait(obj, timeoutSeconds)
      if nargin < 2
        timeoutSeconds = -1;
      end
      nelson.os.internal.process('wait', obj.NativeHandle, timeoutSeconds);
    end

    function terminate(obj)
      nelson.os.internal.process('terminate', obj.NativeHandle);
    end

    function value = get.Command(obj)
      value = nelson.os.internal.process('get', obj.NativeHandle, 'Command');
    end

    function value = get.Arguments(obj)
      value = nelson.os.internal.process('get', obj.NativeHandle, 'Arguments');
    end

    function value = get.WorkingDirectory(obj)
      value = nelson.os.internal.process('get', obj.NativeHandle, 'WorkingDirectory');
    end

    function value = get.ProcessId(obj)
      value = nelson.os.internal.process('get', obj.NativeHandle, 'ProcessId');
    end

    function value = get.Running(obj)
      value = nelson.os.internal.process('get', obj.NativeHandle, 'Running');
    end

    function value = get.ExitCode(obj)
      value = nelson.os.internal.process('get', obj.NativeHandle, 'ExitCode');
    end

    function value = get.BytesAvailable(obj)
      value = nelson.os.internal.process('get', obj.NativeHandle, 'BytesAvailable');
    end
  end
end
%=============================================================================
