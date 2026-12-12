%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef netcdf
  methods (Static)
    function varargout = abort(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.abort', varargin{:});
    end
    function varargout = close(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.close', varargin{:});
    end
    function varargout = copyAtt(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.copyAtt', varargin{:});
    end
    function varargout = create(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.create', varargin{:});
    end
    function varargout = defDim(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.defDim', varargin{:});
    end
    function varargout = defGrp(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.defGrp', varargin{:});
    end
    function varargout = defVar(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.defVar', varargin{:});
    end
    function varargout = defVarChunking(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.defVarChunking', varargin{:});
    end
    function varargout = defVarDeflate(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.defVarDeflate', varargin{:});
    end
    function varargout = defVarFill(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.defVarFill', varargin{:});
    end
    function varargout = defVarFletcher32(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.defVarFletcher32', varargin{:});
    end
    function varargout = defVlen(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.defVlen', varargin{:});
    end
    function varargout = delAtt(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.delAtt', varargin{:});
    end
    function varargout = endDef(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.endDef', varargin{:});
    end
    function varargout = getAtt(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.getAtt', varargin{:});
    end
    function varargout = getChunkCache(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.getChunkCache', varargin{:});
    end
    function varargout = getConstant(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.getConstant', varargin{:});
    end
    function varargout = getConstantNames(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.getConstantNames', varargin{:});
    end
    function varargout = getVar(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.getVar', varargin{:});
    end
    function varargout = inq(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inq', varargin{:});
    end
    function varargout = inqAtt(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqAtt', varargin{:});
    end
    function varargout = inqAttID(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqAttID', varargin{:});
    end
    function varargout = inqAttName(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqAttName', varargin{:});
    end
    function varargout = inqDim(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqDim', varargin{:});
    end
    function varargout = inqDimID(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqDimID', varargin{:});
    end
    function varargout = inqDimIDs(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqDimIDs', varargin{:});
    end
    function varargout = inqFormat(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqFormat', varargin{:});
    end
    function varargout = inqGrpName(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqGrpName', varargin{:});
    end
    function varargout = inqGrpNameFull(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqGrpNameFull', varargin{:});
    end
    function varargout = inqGrpParent(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqGrpParent', varargin{:});
    end
    function varargout = inqGrps(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqGrps', varargin{:});
    end
    function varargout = inqLibVers(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqLibVers', varargin{:});
    end
    function varargout = inqNcid(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqNcid', varargin{:});
    end
    function varargout = inqUnlimDims(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqUnlimDims', varargin{:});
    end
    function varargout = inqUserType(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqUserType', varargin{:});
    end
    function varargout = inqVar(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqVar', varargin{:});
    end
    function varargout = inqVarChunking(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqVarChunking', varargin{:});
    end
    function varargout = inqVarDeflate(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqVarDeflate', varargin{:});
    end
    function varargout = inqVarFill(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqVarFill', varargin{:});
    end
    function varargout = inqVarFletcher32(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqVarFletcher32', varargin{:});
    end
    function varargout = inqVarID(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqVarID', varargin{:});
    end
    function varargout = inqVarIDs(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqVarIDs', varargin{:});
    end
    function varargout = inqVlen(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.inqVlen', varargin{:});
    end
    function varargout = open(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.open', varargin{:});
    end
    function varargout = putAtt(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.putAtt', varargin{:});
    end
    function varargout = putVar(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.putVar', varargin{:});
    end
    function varargout = reDef(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.reDef', varargin{:});
    end
    function varargout = renameAtt(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.renameAtt', varargin{:});
    end
    function varargout = renameDim(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.renameDim', varargin{:});
    end
    function varargout = renameVar(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.renameVar', varargin{:});
    end
    function varargout = setChunkCache(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.setChunkCache', varargin{:});
    end
    function varargout = setDefaultFormat(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.setDefaultFormat', varargin{:});
    end
    function varargout = setFill(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.setFill', varargin{:});
    end
    function varargout = sync(varargin)
      [varargout{1:nargout}] = nelson.io.internal.netcdf('netcdf.sync', varargin{:});
    end
  end
end
%=============================================================================