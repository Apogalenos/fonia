import { dotnet } from './_framework/dotnet.js';
import * as probe from './probe.js';

const { setModuleImports, runMain } = await dotnet.withDiagnosticTracing(false).create();
setModuleImports('probe.js', { ...probe });
await runMain();
