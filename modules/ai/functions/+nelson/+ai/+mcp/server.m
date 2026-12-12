%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Start the Model Context Protocol server over stdio for AI agents.
function server(varargin)
  nelson.ai.internal.mcpServer(varargin{:});
end
%=============================================================================
