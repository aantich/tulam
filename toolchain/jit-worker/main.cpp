#include "llvm/ExecutionEngine/Orc/ExecutionUtils.h"
#include "llvm/ExecutionEngine/Orc/LLJIT.h"
#include "llvm/IR/LLVMContext.h"
#include "llvm/IR/Module.h"
#include "llvm/IRReader/IRReader.h"
#include "llvm/Support/Error.h"
#include "llvm/Support/JSON.h"
#include "llvm/Support/SourceMgr.h"
#include "llvm/Support/TargetSelect.h"
#include "llvm/Support/raw_ostream.h"

#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <fcntl.h>
#include <fstream>
#include <iostream>
#include <memory>
#include <optional>
#include <sstream>
#include <string>
#include <unistd.h>
#include <vector>

using namespace llvm;
using namespace llvm::orc;

namespace {

#ifndef TULAM_JIT_PROTOCOL_VERSION
#error "TULAM_JIT_PROTOCOL_VERSION must be supplied by the toolchain build"
#endif

constexpr int ProtocolVersion = TULAM_JIT_PROTOCOL_VERSION;

struct CapturedOutput {
  std::string standardOutput;
  std::string standardError;
  long long executionMicros;
};

std::string errorText(Error error) { return toString(std::move(error)); }

void send(json::Object response) {
  outs() << json::Value(std::move(response)) << '\n';
  outs().flush();
}

json::Object failure(int requestId, StringRef message, std::size_t modules) {
  return json::Object{{"kind", "failed"},
                      {"id", requestId},
                      {"failure", message},
                      {"loadedModules", static_cast<long long>(modules)}};
}

std::string readFile(const std::string &path) {
  std::ifstream stream(path, std::ios::binary);
  std::ostringstream contents;
  contents << stream.rdbuf();
  return contents.str();
}

Expected<CapturedOutput> invokeCaptured(void (*entry)(), int requestId) {
  char outputTemplate[] = "/tmp/tulam-jit-stdout-XXXXXX";
  char errorTemplate[] = "/tmp/tulam-jit-stderr-XXXXXX";
  int output = mkstemp(outputTemplate);
  int errors = mkstemp(errorTemplate);
  int savedOutput = dup(STDOUT_FILENO);
  int savedErrors = dup(STDERR_FILENO);
  auto cleanup = [&]() {
    if (savedOutput >= 0) {
      dup2(savedOutput, STDOUT_FILENO);
      close(savedOutput);
    }
    if (savedErrors >= 0) {
      dup2(savedErrors, STDERR_FILENO);
      close(savedErrors);
    }
    if (output >= 0)
      close(output);
    if (errors >= 0)
      close(errors);
  };

  if (output < 0 || errors < 0 || savedOutput < 0 || savedErrors < 0) {
    cleanup();
    return createStringError(inconvertibleErrorCode(),
                             "request %d: could not create output capture",
                             requestId);
  }

  std::fflush(nullptr);
  std::cout.flush();
  std::cerr.flush();
  if (dup2(output, STDOUT_FILENO) < 0 || dup2(errors, STDERR_FILENO) < 0) {
    cleanup();
    return createStringError(inconvertibleErrorCode(),
                             "request %d: could not redirect output",
                             requestId);
  }

  auto started = std::chrono::steady_clock::now();
  entry();
  auto finished = std::chrono::steady_clock::now();
  std::fflush(nullptr);
  std::cout.flush();
  std::cerr.flush();
  cleanup();

  CapturedOutput captured{
      readFile(outputTemplate), readFile(errorTemplate),
      std::chrono::duration_cast<std::chrono::microseconds>(finished - started)
          .count()};
  unlink(outputTemplate);
  unlink(errorTemplate);
  return captured;
}

Expected<std::unique_ptr<LLJIT>> createJIT() {
  InitializeNativeTarget();
  InitializeNativeTargetAsmPrinter();
  InitializeNativeTargetAsmParser();

  auto jit = LLJITBuilder().create();
  if (!jit)
    return jit.takeError();
  auto generator = DynamicLibrarySearchGenerator::GetForCurrentProcess(
      (*jit)->getDataLayout().getGlobalPrefix());
  if (!generator)
    return generator.takeError();
  (*jit)->getMainJITDylib().addGenerator(std::move(*generator));
  return jit;
}

class Worker {
public:
  explicit Worker(std::unique_ptr<LLJIT> jit) : jit_(std::move(jit)) {}

  bool handle(const json::Object &request) {
    auto protocol = request.getInteger("protocol");
    auto requestId = request.getInteger("id");
    auto command = request.getString("command");
    if (!protocol || !requestId || !command) {
      send(failure(0, "request is missing protocol, id, or command",
                   trackers_.size()));
      return true;
    }
    if (*protocol != ProtocolVersion) {
      send(failure(static_cast<int>(*requestId),
                   "unsupported JIT protocol version", trackers_.size()));
      return true;
    }
    if (*command == "ping") {
      send(json::Object{{"kind", "pong"},
                        {"id", *requestId},
                        {"loadedModules",
                         static_cast<long long>(trackers_.size())}});
      return true;
    }
    if (*command == "shutdown") {
      send(json::Object{{"kind", "stopped"}, {"id", *requestId}});
      return false;
    }
    if (*command != "load-run") {
      send(failure(static_cast<int>(*requestId), "unknown worker command",
                   trackers_.size()));
      return true;
    }

    auto modulePath = request.getString("modulePath");
    auto entrySymbol = request.getString("entrySymbol");
    if (!modulePath || !entrySymbol) {
      send(failure(static_cast<int>(*requestId),
                   "load-run requires modulePath and entrySymbol",
                   trackers_.size()));
      return true;
    }
    run(static_cast<int>(*requestId), *modulePath, *entrySymbol);
    return true;
  }

private:
  void run(int requestId, StringRef modulePath, StringRef entrySymbol) {
    auto context = std::make_unique<LLVMContext>();
    SMDiagnostic parseDiagnostic;
    auto module = parseIRFile(modulePath, parseDiagnostic, *context);
    if (!module) {
      std::string message;
      raw_string_ostream stream(message);
      parseDiagnostic.print("tulam-jit-worker", stream);
      send(failure(requestId, stream.str(), trackers_.size()));
      return;
    }
    module->setDataLayout(jit_->getDataLayout());
    module->setTargetTriple(jit_->getTargetTriple());

    auto tracker = jit_->getMainJITDylib().createResourceTracker();
    if (auto problem = jit_->addIRModule(
            tracker, ThreadSafeModule(std::move(module), std::move(context)))) {
      send(failure(requestId, errorText(std::move(problem)), trackers_.size()));
      return;
    }
    auto symbol = jit_->lookup(entrySymbol);
    if (!symbol) {
      send(failure(requestId, errorText(symbol.takeError()), trackers_.size()));
      return;
    }

    trackers_.push_back(tracker);
    auto entry = symbol->toPtr<void (*)()>();
    auto captured = invokeCaptured(entry, requestId);
    if (!captured) {
      send(failure(requestId, errorText(captured.takeError()), trackers_.size()));
      return;
    }
    send(json::Object{
        {"kind", "completed"},
        {"id", requestId},
        {"stdout", captured->standardOutput},
        {"stderr", captured->standardError},
        {"loadedModules", static_cast<long long>(trackers_.size())},
        {"executionMicros", captured->executionMicros}});
  }

  std::unique_ptr<LLJIT> jit_;
  std::vector<ResourceTrackerSP> trackers_;
};

} // namespace

int main() {
  auto jit = createJIT();
  if (!jit) {
    errs() << "could not initialize LLVM ORC: " << errorText(jit.takeError())
           << '\n';
    return 1;
  }

  send(json::Object{{"kind", "ready"},
                    {"protocol", ProtocolVersion},
                    {"workerPid", static_cast<long long>(getpid())}});
  Worker worker(std::move(*jit));
  std::string line;
  while (std::getline(std::cin, line)) {
    auto parsed = json::parse(line);
    if (!parsed) {
      send(failure(0, errorText(parsed.takeError()), 0));
      continue;
    }
    auto *request = parsed->getAsObject();
    if (!request) {
      send(failure(0, "request must be a JSON object", 0));
      continue;
    }
    if (!worker.handle(*request))
      break;
  }
  return 0;
}
