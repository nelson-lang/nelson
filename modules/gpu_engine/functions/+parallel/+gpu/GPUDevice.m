%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef GPUDevice < handle
  properties (SetAccess = private)
    Index
    Name
    Vendor
    Architecture
    Backend
    MaxBufferSize
    % threads of one workgroup in all, along x, y and z, and workgroups along each dimension
    MaxThreadsPerBlock
    MaxThreadBlockSize
    MaxGridSize
  end

  properties (Dependent, SetAccess = private)
    % bytes held by the gpuArrays alive now, and bytes kept for reuse (counted by Nelson: the
    % back-end reports no free memory)
    AllocatedBytes
    PooledBytes
    % compiled kernels kept on disk between sessions: their folder and their size in bytes
    DiskCacheFolder
    DiskCacheBytes
  end

  methods
    function obj = GPUDevice(info)
      obj.Index = info.Index;
      obj.Name = info.Name;
      obj.Vendor = info.Vendor;
      obj.Architecture = info.Architecture;
      obj.Backend = info.Backend;
      obj.MaxBufferSize = info.MaxBufferSize;
      obj.MaxThreadsPerBlock = info.MaxThreadsPerBlock;
      obj.MaxThreadBlockSize = info.MaxThreadBlockSize;
      obj.MaxGridSize = info.MaxGridSize;
    end

    function value = get.AllocatedBytes(obj)
      memory = nelson.gpu.internal.memory();
      value = memory(1);
    end

    function value = get.PooledBytes(obj)
      memory = nelson.gpu.internal.memory();
      value = memory(2);
    end

    function value = get.DiskCacheFolder(obj)
      [~, value] = nelson.gpu.internal.memory();
    end

    function value = get.DiskCacheBytes(obj)
      memory = nelson.gpu.internal.memory();
      value = memory(3);
    end

    function wait(obj)
      % returns once every command submitted to the device has finished
      nelson.gpu.internal.wait();
    end

    function reset(obj)
      % releases the buffers kept for reuse and the compiled kernels, in memory and on disk;
      % the gpuArrays are kept
      nelson.gpu.internal.reset();
    end
  end
end
%=============================================================================
