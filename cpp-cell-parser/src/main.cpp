// Parses a notebook cell with clang's incremental parser (the one clang-repl and
// xeus-cpp use) and prints the cell's top-level declarations and preprocessor
// directives as JSON.
//
// Any arguments are passed to the compiler, e.g. -resource-dir and -isystem flags.

#include <iostream>
#include <iterator>
#include <memory>
#include <string>
#include <vector>

#include "clang/AST/Decl.h"
#include "clang/AST/DeclBase.h"
#include "clang/AST/Stmt.h"
#include "clang/Basic/SourceLocation.h"
#include "clang/Basic/SourceManager.h"
#include "clang/Frontend/CompilerInstance.h"
#include "clang/Interpreter/Interpreter.h"
#include "clang/Interpreter/PartialTranslationUnit.h"
#include "clang/Lex/PPCallbacks.h"
#include "clang/Lex/Preprocessor.h"
// Interpreter.h only forward-declares the LLJITBuilder in its default arguments.
#include "llvm/ExecutionEngine/Orc/LLJIT.h"
#include "llvm/Support/Casting.h"
#include "llvm/Support/Error.h"
#include "llvm/Support/raw_ostream.h"

// The interpreter names each parsed input "input_line_N". These buffers have no file entry.
static bool isFromInput(const clang::SourceManager& SM, clang::SourceLocation loc) {
    if (loc.isInvalid()) {
        return false;
    }
    clang::FileID fileID = SM.getFileID(SM.getExpansionLoc(loc));
    if (SM.getFileEntryRefForID(fileID)) {
        return false;
    }
    if (auto buffer = SM.getBufferOrNone(fileID)) {
        return buffer->getBufferIdentifier().starts_with("input_line_");
    }
    return false;
}

// A trailing expression without a semicolon gets wrapped in a synthesized call for value
// printing, which has no begin location. The original expression is among its arguments.
static clang::SourceLocation firstBeginLoc(const clang::Stmt* stmt) {
    if (!stmt) {
        return {};
    }
    if (stmt->getBeginLoc().isValid()) {
        return stmt->getBeginLoc();
    }
    for (const clang::Stmt* child : stmt->children()) {
        clang::SourceLocation loc = firstBeginLoc(child);
        if (loc.isValid()) {
            return loc;
        }
    }
    return {};
}

struct Pos {
    bool valid = false;
    unsigned line = 0;
    unsigned col = 0;
};

static Pos toPos(const clang::SourceManager& SM, clang::SourceLocation loc) {
    clang::PresumedLoc presumed = SM.getPresumedLoc(loc);
    if (presumed.isInvalid()) {
        return {};
    }
    return {true, presumed.getLine(), presumed.getColumn()};
}

struct Item {
    std::string type;
    Pos start;
    Pos end;
};

class PreprocessorCallbacks : public clang::PPCallbacks {
    std::vector<Item>& items_;
    clang::SourceManager& SM_;

public:
    PreprocessorCallbacks(std::vector<Item>& items, clang::SourceManager& SM)
        : items_(items), SM_(SM) {}

    void InclusionDirective(clang::SourceLocation HashLoc,
                            const clang::Token&,
                            llvm::StringRef FileName,
                            bool,
                            clang::CharSourceRange,
                            clang::OptionalFileEntryRef,
                            llvm::StringRef,
                            llvm::StringRef,
                            const clang::Module*,
                            bool,
                            clang::SrcMgr::CharacteristicKind) override {
        add("Include", HashLoc, 8 + FileName.size()); // Rough estimate
    }

    void MacroDefined(const clang::Token& MacroNameTok, const clang::MacroDirective*) override {
        add("Define", MacroNameTok.getLocation(), MacroNameTok.getLength());
    }

private:
    void add(const char* type, clang::SourceLocation loc, unsigned length) {
        if (!isFromInput(SM_, loc)) {
            return;
        }
        Pos start = toPos(SM_, loc);
        if (start.valid) {
            items_.push_back({type, start, {true, start.line, start.col + length}});
        }
    }
};

static void printPos(const char* prefix, const Pos& pos) {
    if (pos.valid) {
        std::cout << ",\"" << prefix << "_line\":" << pos.line;
        std::cout << ",\"" << prefix << "_ch\":" << pos.col;
    } else {
        std::cout << ",\"" << prefix << "_line\":null";
        std::cout << ",\"" << prefix << "_ch\":null";
    }
}

static int fail(llvm::Error err) {
    llvm::errs() << "cpp-cell-parser: " << llvm::toString(std::move(err)) << "\n";
    return 1;
}

int main(int argc, char* argv[]) {
    std::string code((std::istreambuf_iterator<char>(std::cin)), std::istreambuf_iterator<char>());

    std::vector<const char*> args(argv + 1, argv + argc);
    // We only need the AST. With -fsyntax-only the interpreter does no code generation
    // and never starts a JIT.
    args.push_back("-fsyntax-only");

    clang::IncrementalCompilerBuilder builder;
    builder.SetCompilerArgs(args);
    auto ci = builder.CreateCpp();
    if (!ci) {
        return fail(ci.takeError());
    }

    auto interpOrErr = clang::Interpreter::create(std::move(*ci));
    if (!interpOrErr) {
        return fail(interpOrErr.takeError());
    }
    std::unique_ptr<clang::Interpreter> interp = std::move(*interpOrErr);

    clang::CompilerInstance& CI = *interp->getCompilerInstance();
    clang::SourceManager& SM = CI.getSourceManager();

    std::vector<Item> items;
    CI.getPreprocessor().addPPCallbacks(std::make_unique<PreprocessorCallbacks>(items, SM));

    auto ptu = interp->Parse(code);
    if (ptu) {
        for (clang::Decl* decl : ptu->TUPart->decls()) {
            // Skip compiler-generated decls, such as the closure class of a lambda.
            if (decl->isImplicit()) {
                continue;
            }
            clang::SourceRange range = decl->getSourceRange();
            if (auto* stmtDecl = llvm::dyn_cast<clang::TopLevelStmtDecl>(decl)) {
                if (range.getBegin().isInvalid()) {
                    range.setBegin(firstBeginLoc(stmtDecl->getStmt()));
                }
            }
            clang::SourceLocation loc = decl->getLocation().isValid() ? decl->getLocation() : range.getBegin();
            if (!isFromInput(SM, loc)) {
                continue;
            }
            items.push_back({decl->getDeclKindName(),
                             toPos(SM, range.getBegin()),
                             toPos(SM, range.getEnd())});
        }
    } else {
        // The errors were already reported as diagnostics on stderr. Like before, we
        // still print the preprocessor directives but no declarations.
        llvm::consumeError(ptu.takeError());
    }

    std::cout << "[";
    bool first = true;
    for (const Item& item : items) {
        if (!first) {
            std::cout << ",";
        }
        first = false;

        std::cout << "{\"type\":\"" << item.type << "\"";
        printPos("start", item.start);
        printPos("end", item.end);
        std::cout << "}";
    }
    std::cout << "]" << std::endl;

    return 0;
}
