%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% sspPath = sspExportContent(nflowContent, sspFile)
%
% Export a diagram (given as its .nflow JSON content) to an SSP file and
% return the produced path. Internal RPC helper invoked by the editor's
% Export-as-SSP action from the interpreter thread.
%
% The diagram is written to a temporary file and given to NFlow.ssp.export: a
% composition of FMU blocks (e.g. one opened from an SSP) references the same
% FMUs, and any other diagram is compiled to one FMI 3.0 FMU component whose
% Inports and Outports are the connectors of the system.
% See NFlow.ssp.import, which does the inverse for File > Open SSP.
%=============================================================================
function sspPath = sspExportContent(nflowContent, sspFile)
  narginchk(2, 2);
  tmp = [tempname(), '.nflow'];
  fid = fopen(tmp, 'wt');
  if fid == -1
    error('Nelson:nflow_gui:sspExport', 'Could not stage a temporary model for SSP export.');
  end
  fwrite(fid, nflowContent);
  fclose(fid);
  cleanup = onCleanup(@() ssp_export_delete(tmp)); %#ok<NLS0004>
  % A diagram without a name of its own takes the name of the file.
  args = {};
  try
    doc = jsondecode(nflowContent);
  catch
    doc = struct();
  end
  if ~isfield(doc, 'name') || isempty(doc.name)
    [~, name] = fileparts(char(sspFile));
    args = {'Name', name};
  end
  sspPath = NFlow.ssp.export(tmp, char(sspFile), args{:});
end
%=============================================================================
function ssp_export_delete(p)
  if isfile(p)
    delete(p);
  end
end
%=============================================================================
