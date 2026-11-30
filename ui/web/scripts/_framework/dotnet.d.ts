// The part of .NET's loader that main.ts uses. The build puts the loader in
// wwwroot/_framework, and its full declarations ship in the runtime's NuGet
// package as dotnet.d.ts

export interface DotnetHostBuilder {
  withConfig(config: { pthreadPoolInitialSize?: number; pthreadPoolUnusedSize?: number }): DotnetHostBuilder;
  withEnvironmentVariable(name: string, value: string): DotnetHostBuilder;
  withApplicationArguments(...args: string[]): DotnetHostBuilder;
  create(): Promise<{ runMain(): Promise<number> }>;
}

export declare const dotnet: DotnetHostBuilder;
