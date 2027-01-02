%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function cases = nflow_xval_export(root, withFmi2)
  % Cross-validation, NFlow side. Each case is imported, simulated (its
  % trajectories written to <case>_nflow.csv) and exported as SSP 2.0 and
  % SSP 1.0 packages (<case>_ssp20.ssp, <case>_ssp10.ssp) for the other tools.
  % SignalConditioning2 is also simulated with iterative coupling
  % (SignalConditioning2_iter_nflow.csv), the master of a tool that runs a
  % feedthrough chain within the communication step.
  % The FMI 2.0 cases (names ending with 2) are left out when withFmi2 is false.
  ex = [modulepath('nflow_fmi', 'root'), '/examples'];
  if ~isdir(root)
    mkdir(root);
  end
  src = [root, '/src_fmi2'];
  mkdir(src);
  % The FMI 2.0 Reference FMUs, for the tools that only simulate FMI 2.0.
  txt = fileread([ex, '/ReferenceFmus.ssd']);
  for n = {'VanDerPol', 'BouncingBall', 'Dahlquist'}
    copyfile([ex, '/', n{1}, '_fmi2.fmu'], [src, '/', n{1}, '_fmi2.fmu']);
    txt = strrep(txt, ['source="', n{1}, '.fmu"'], ['source="', n{1}, '_fmi2.fmu"']);
  end
  filewrite([src, '/ReferenceFmus2.ssd'], strrep(txt, 'name="ReferenceFmus"', 'name="ReferenceFmus2"'));
  copyfile([ex, '/ReferenceFmus.ssv'], [src, '/ReferenceFmus.ssv']);
  txt = fileread([ex, '/SignalConditioning.ssd']);
  for n = {'BouncingBall', 'Feedthrough'}
    copyfile([ex, '/', n{1}, '_fmi2.fmu'], [src, '/', n{1}, '_fmi2.fmu']);
    txt = strrep(txt, ['source="', n{1}, '.fmu"'], ['source="', n{1}, '_fmi2.fmu"']);
  end
  filewrite([src, '/SignalConditioning2.ssd'], ...
    strrep(txt, 'name="SignalConditioning"', 'name="SignalConditioning2"'));
  cases = {'ReferenceFmus', [ex, '/ReferenceFmus.ssd'];
    'ReferenceFmus2', [src, '/ReferenceFmus2.ssd'];
    'SignalConditioning', [ex, '/SignalConditioning.ssd'];
    'SignalConditioning2', [src, '/SignalConditioning2.ssd'];
    'GainChain', [ex, '/GainChain.ssp']};
  if nargin > 1 && ~withFmi2
    cases = cases(~endsWith(cases(:, 1), '2'), :);
  end
  for k = 1:size(cases, 1)
    name = cases{k, 1};
    w = [root, '/', name];
    mkdir(w);
    nflowFile = NFlow.ssp.import(cases{k, 2}, w);
    writeTrajectories(sim(nflowFile), [root, '/', name, '_nflow.csv']);
    NFlow.ssp.export(nflowFile, [root, '/', name, '_ssp20.ssp'], 'SSPVersion', '2.0');
    NFlow.ssp.export(nflowFile, [root, '/', name, '_ssp10.ssp'], 'SSPVersion', '1.0', 'Tolerant', true);
    if strcmp(name, 'SignalConditioning2')
      m = jsondecode(fileread(nflowFile));
      m.iterativeCoupling = true;
      iterFile = [w, '/', name, '_iter.nflow'];
      filewrite(iterFile, jsonencode(m));
      writeTrajectories(sim(iterFile), [root, '/', name, '_iter_nflow.csv']);
    end
  end
  cases = cases(:, 1)';
end
%=============================================================================
function writeTrajectories(out, file)
  f = fieldnames(out);
  f = f(~strcmp(f, 'tout') & ~strcmp(f, 'logsout'));
  M = out.tout(:);
  for i = 1:numel(f)
    v = out.(f{i});
    if isstruct(v)
      v = v.signals.values;
    end
    M = [M, double(v(:))]; %#ok<AGROW>
  end
  fid = fopen(file, 'wt');
  fprintf(fid, 'time');
  fprintf(fid, ',%s', f{:});
  fprintf(fid, '\n');
  fprintf(fid, [repmat('%.17g,', 1, size(M, 2) - 1), '%.17g\n'], M');
  fclose(fid);
end
%=============================================================================
