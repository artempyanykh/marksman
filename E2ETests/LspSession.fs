module Marksman.E2E.LspSession

open System
open System.Collections.Concurrent
open System.Diagnostics
open System.Reflection
open System.Text
open System.Threading.Tasks
open Newtonsoft.Json.Linq
open StreamJsonRpc

/// Generous enough for a slow CI machine; a healthy server answers in milliseconds.
let private responseTimeout = TimeSpan.FromSeconds(30.0)

/// An LSP client connected over stdio to a freshly started `marksman server` process.
type LspSession(binary: string) =
    let serverProcess =
        let startInfo =
            ProcessStartInfo(
                binary,
                [ "server" ],
                RedirectStandardInput = true,
                RedirectStandardOutput = true,
                RedirectStandardError = true,
                UseShellExecute = false
            )

        Process.Start(startInfo)

    // The server logs to stderr. Keep the log to explain failures: a crashing binary
    // otherwise only shows up as a lost connection.
    let serverLog = StringBuilder()

    do
        serverProcess.ErrorDataReceived.Add(fun args ->
            if not (isNull args.Data) then
                lock serverLog (fun () -> serverLog.AppendLine(args.Data) |> ignore))

        serverProcess.BeginErrorReadLine()

    let diagnosticsByFileName =
        ConcurrentDictionary<string, TaskCompletionSource<JToken>>()

    let diagnosticsFor (fileName: string) =
        diagnosticsByFileName.GetOrAdd(fileName, fun _ -> TaskCompletionSource<JToken>())

    let rpc =
        let handler =
            new HeaderDelimitedMessageHandler(
                serverProcess.StandardInput.BaseStream,
                serverProcess.StandardOutput.BaseStream,
                new JsonMessageFormatter()
            )

        let rpc = new JsonRpc(handler)

        let onPublishDiagnostics =
            Action<JToken>(fun pars ->
                let fileName = Uri(pars.Value<string>("uri")).Segments |> Array.last
                (diagnosticsFor fileName).TrySetResult(pars["diagnostics"]) |> ignore)

        rpc.AddLocalRpcMethod(
            onPublishDiagnostics.GetMethodInfo(),
            onPublishDiagnostics.Target,
            JsonRpcMethodAttribute(
                "textDocument/publishDiagnostics",
                UseSingleObjectParameterDeserialization = true
            )
        )

        rpc.StartListening()
        rpc

    let orFailWithServerLog (what: string) (work: Task<'T>) : Task<'T> =
        task {
            try
                return! work.WaitAsync(responseTimeout)
            with ex ->
                // If the server has died, wait for the rest of its stderr to arrive.
                if serverProcess.WaitForExit(2000) then
                    serverProcess.WaitForExit()

                let log = lock serverLog (fun () -> serverLog.ToString())

                return
                    raise (Exception($"'{what}' failed: {ex.Message}\nServer stderr:\n{log}", ex))
        }

    member _.Request(method: string, pars: obj) : Task<JToken> =
        orFailWithServerLog method (rpc.InvokeWithParameterObjectAsync<JToken>(method, pars))

    member _.Notify(method: string, pars: obj) : Task =
        rpc.NotifyWithParameterObjectAsync(method, pars)

    /// The diagnostics the server first published for the document with the given file name.
    member _.DiagnosticsFor(fileName: string) : Task<JToken> =
        orFailWithServerLog $"diagnostics for {fileName}" (diagnosticsFor fileName).Task

    /// Runs the LSP shutdown sequence and returns the exit code of the server process.
    member _.ShutdownAndExit() : Task<int> =
        orFailWithServerLog
            "shutdown and exit"
            (task {
                let! _ = rpc.InvokeAsync<JToken>("shutdown")
                do! rpc.NotifyAsync("exit")
                do! serverProcess.WaitForExitAsync()
                return serverProcess.ExitCode
            })

    interface IDisposable with
        member _.Dispose() =
            rpc.Dispose()

            if not serverProcess.HasExited then
                serverProcess.Kill(entireProcessTree = true)

            serverProcess.Dispose()
