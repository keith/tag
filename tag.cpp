#include <array>
#include <cctype>
#include <fstream>
#include <iomanip>
#include <iostream>
#include <iterator>
#include <optional>
#include <regex>
#include <sstream>
#include <unistd.h>
#include <utility>

#define let const auto

static const std::string QF_FILE("/tmp/tag_qf");
static const std::regex FILE_REGEX("^(?:(?:\x1b\\[[^m]*m)+)?([^\x1b]+)");
static const std::regex
    LINE_NUMBER_MATCH("^(?:(?:\x1b\\[[^m]*m)+)?(\\d+)(?:(?:\x1b\\[0?m(?:\x1b\\["
                      "K)?)+)?:(?:\x1b\\[0?m)?(\\d+)(?:\x1b\\[0?m)?:(.*)");
// Context lines are "12-text" where matches are "12:34:text". The colors are
// required, without them this would also match a path like 2024-notes.md
static const std::regex CONTEXT_LINE_MATCH(
    "^(?:\x1b\\[[^m]*m)+(\\d+)(?:\x1b\\[0?m(?:\x1b\\[K)?)+-");
// A line that is nothing but a colored path
static const std::regex
    PATH_LINE_REGEX("^(?:\x1b\\[[^m]*m)+([^\x1b]+)(?:\x1b\\[[^m]*[mK])*\\s*$");
const std::regex ANSI_REGEX("\x1b\\[[0-9;]*[mG]");

class Command {
  const std::string cmd_id_;
  const std::string cmd_;
  const std::string extraArgs_ = "";
  const bool includeFiles_ = false;
  [[nodiscard]] std::string command(const std::string &args) const {
    return cmd_ + " " + extraArgs_ + " " + args;
  }

  [[nodiscard]] std::string
  commandWithoutDefaultArgs(const std::string &args) const {
    return cmd_ + " " + args;
  }

public:
  Command(std::string cmd, const char *extraArgs)
      : cmd_id_(cmd), cmd_(cmd), extraArgs_(extraArgs) {}

  Command(std::string cmd, bool includeFiles)
      : cmd_id_(cmd), cmd_(cmd), includeFiles_(includeFiles) {}

  Command(std::string cmd_id, std::string cmd, bool includeFiles)
      : cmd_id_(cmd_id), cmd_(cmd), includeFiles_(includeFiles) {}

  std::string cmd_id() const { return cmd_id_; }
  bool includeFiles() const { return includeFiles_; }

  [[nodiscard]] int
  run(const std::string &args,
      std::function<void(const std::string &)> callback) const {
    FILE *pipe = popen(this->command(args).c_str(), "r");
    if (!pipe) {
      std::cerr << "error: failed to launch process" << std::endl;
      return 1;
    }

    char *line = nullptr;
    size_t _len = 0;

    while (getline(&line, &_len, pipe) != -1)
      callback(line);
    free(line);

    int status = pclose(pipe);
    if (WIFEXITED(status))
      return WEXITSTATUS(status);
    if (WIFSIGNALED(status))
      return WTERMSIG(status);

    return status;
  }

  [[nodiscard]] int runWithoutDefaultArgs(const std::string &args) const {
    int status = std::system(this->commandWithoutDefaultArgs(args).c_str());
    if (WIFEXITED(status))
      return WEXITSTATUS(status);

    return status;
  }
};

static const std::array COMMANDS{
    Command("rg", "--heading --color always --column --with-filename"),
    Command("ag", "--group --color --column"),
    Command("fd", true),
    Command("fdfind", true),
    Command("find", true),
    Command("ls", true),
    Command("git-status", "git -c color.status=always status -sb", true),
};

[[nodiscard]] static bool isZSH() {
  if (let *shell = std::getenv("SHELL"))
    if (std::string(shell).find("zsh") != std::string::npos)
      return true;

  return false;
}

static inline void rstrip(std::string &s) {
  s.erase(std::find_if(s.rbegin(), s.rend(),
                       [](unsigned char ch) { return !std::isspace(ch); })
              .base(),
          s.end());
}

static inline void stripLsClassifier(std::string &line) {
  if (line.find_last_of("*@=%|") == line.size() - 1) {
    line.pop_back();
  }
}

[[nodiscard]] static int octalDigitValue(char c) { return c - '0'; }

[[nodiscard]] static bool isOctalDigit(char c) { return c >= '0' && c <= '7'; }

[[nodiscard]] static std::string unquoteGitPath(const std::string &path) {
  if (path.size() < 2 || path.front() != '"' || path.back() != '"')
    return path;

  std::string result;
  for (size_t i = 1; i < path.size() - 1; ++i) {
    char c = path[i];
    if (c != '\\' || i + 1 >= path.size() - 1) {
      result += c;
      continue;
    }

    char escaped = path[++i];
    if (isOctalDigit(escaped)) {
      int value = octalDigitValue(escaped);
      for (int count = 1;
           count < 3 && i + 1 < path.size() - 1 && isOctalDigit(path[i + 1]);
           ++count) {
        value = value * 8 + octalDigitValue(path[++i]);
      }
      result += static_cast<char>(value);
      continue;
    }

    switch (escaped) {
    case 'a':
      result += '\a';
      break;
    case 'b':
      result += '\b';
      break;
    case 'f':
      result += '\f';
      break;
    case 'n':
      result += '\n';
      break;
    case 'r':
      result += '\r';
      break;
    case 't':
      result += '\t';
      break;
    case 'v':
      result += '\v';
      break;
    default:
      result += escaped;
      break;
    }
  }

  return result;
}

[[nodiscard]] static std::string parseGitStatusPath(std::string path) {
  static const std::string separator(" -> ");
  rstrip(path);

  let renameSeparator = path.find(separator);
  if (renameSeparator != std::string::npos) {
    path = path.substr(renameSeparator + separator.size());
  }

  return unquoteGitPath(path);
}

// FIXME: cleanup somehow
[[nodiscard]] static std::string
vimEditCommand(const std::string &path,
               std::optional<std::pair<int, int>> location,
               const std::string &vimArgs = "") {
  const std::string prefix =
      "eval '$EDITOR " + vimArgs + "\\\"" + path + "\\\"";
  if (location) {
    let line = std::to_string(std::get<0>(*location));
    let col = std::to_string(std::get<1>(*location));
    return prefix + " \\\"+call cursor(" + line + ", " + col + ")\\\"'";
  }

  return prefix + "'";
}

[[nodiscard]] static std::string aliasForCommand(const std::string index,
                                                 const std::string &command) {
  return "alias e" + index + "=\"" + command + "\"";
}

[[nodiscard]] static std::string aliasForCommand(int index,
                                                 const std::string &command) {
  return aliasForCommand(std::to_string(index), command);
}

[[nodiscard]] static bool isSafeShellWordChar(unsigned char c) {
  return std::isalnum(c) || c == '_' || c == '-' || c == '.' || c == '/';
}

[[nodiscard]] static std::string shellEscapeWord(const std::string &word) {
  if (word.empty())
    return "''";

  std::string result;
  for (char c : word) {
    let unsignedC = static_cast<unsigned char>(c);
    if (isSafeShellWordChar(unsignedC)) {
      result += c;
    } else {
      result += '\\';
      result += c;
    }
  }

  return result;
}

[[nodiscard]] static std::string doubleQuoteForShell(const std::string &word) {
  std::string result("\"");
  for (char c : word) {
    if (c == '\\' || c == '"' || c == '$' || c == '`')
      result += '\\';

    result += c;
  }

  result += '"';
  return result;
}

[[nodiscard]] static std::string directoryForPath(const std::string &path) {
  if (path.empty())
    return ".";

  let lastCharacter = path.find_last_not_of('/');
  if (lastCharacter == std::string::npos)
    return "/";

  let separator = path.find_last_of('/', lastCharacter);
  if (separator == std::string::npos)
    return ".";
  if (separator == 0)
    return "/";

  let directoryEnd = path.find_last_not_of('/', separator);
  if (directoryEnd == std::string::npos)
    return "/";

  return path.substr(0, directoryEnd + 1);
}

[[nodiscard]] static std::string executablePath(const std::string &path) {
  if (path.starts_with('/') || path.starts_with("./"))
    return path;

  return "./" + path;
}

static void writeGlobalAliases(std::ostream &os, int index,
                               const std::string &path) {
  let indexString = std::to_string(index);
  os << "alias -g f" << indexString << "="
     << doubleQuoteForShell(shellEscapeWord(executablePath(path))) << std::endl;
  os << "alias -g d" << indexString << "="
     << doubleQuoteForShell(shellEscapeWord(directoryForPath(path)))
     << std::endl;
}

static void printAliasedLine(int index, std::string line) {
  std::cout << "[\x1b[0;31m" << index << "\x1b[0m] " << line;
}

[[nodiscard]] static std::string stripAnsi(const std::string line) {
  std::stringstream result;
  std::regex_replace(std::ostream_iterator<char>(result), line.begin(),
                     line.end(), ANSI_REGEX, "");

  return result.str();
}

[[nodiscard]] static std::string formatQFLine(const std::string &path, int lnum,
                                              int col,
                                              const std::string line = "") {
  return path + ":" + std::to_string(lnum) + ":" + std::to_string(col) + ":" +
         line;
}

[[nodiscard]] static bool isBlank(const std::string &line) {
  return line.find_first_not_of(" \t\r\n") == std::string::npos;
}

[[nodiscard]] static int
runAndWriteFile(const Command cmd, std::string outputFile, std::string args) {
  std::string currentFile;
  int aliasIndex = 1;
  std::ofstream os(outputFile);
  std::ofstream qfOS(QF_FILE);

  os << aliasForCommand("all", vimEditCommand(QF_FILE, std::nullopt, "-q "))
     << std::endl;

  let addAlias = [&](const std::string &path,
                     std::optional<std::pair<int, int>> location,
                     const std::string &line) {
    os << aliasForCommand(aliasIndex, vimEditCommand(path, location))
       << std::endl;
    if (isZSH()) {
      writeGlobalAliases(os, aliasIndex, path);
    }

    printAliasedLine(aliasIndex, line);
    ++aliasIndex;
  };

  let addFileAlias = [&](const std::string &path, const std::string &line) {
    qfOS << formatQFLine(path, 1, 1, "") << std::endl;
    addAlias(path, std::nullopt, line);
  };

  // Search tools print a path the same way whether it's the heading above a
  // file's results, or the result itself when they only list files (-l). Only
  // the next line tells those apart (a list continues with another path, or
  // ends), so the first line of output is held back until the second arrives.
  enum class Output { Unknown, Results, FileList };
  Output output = Output::Unknown;
  std::optional<std::string> heldLine;
  // Headings are only printed first or after a blank line. Without relying on
  // that, anything unrecognized below a heading, like the -- between groups
  // of context lines, would be mistaken for the next file.
  bool atBlockStart = true;

  let handleSearchLine = [&](const std::string &line) {
    std::smatch match;
    if (output == Output::FileList) {
      if (std::regex_search(line, match, PATH_LINE_REGEX)) {
        std::string path = match.str(1);
        rstrip(path);
        addFileAlias(path, line);
      } else {
        std::cout << line;
      }
      return;
    }

    let wasBlockStart = std::exchange(atBlockStart, isBlank(line));
    if (std::regex_search(line, match, LINE_NUMBER_MATCH)) {
      // TODO: https://github.com/keith/tag/issues/24
      if (!currentFile.size()) {
        std::cout << line;
        return;
      }

      let lnum = std::stoi(match.str(1));
      let col = std::stoi(match.str(2));
      let leftover = stripAnsi(match.str(3));

      qfOS << formatQFLine(currentFile, lnum, col, leftover) << std::endl;
      addAlias(currentFile, std::make_pair(lnum, col), line);
    } else if (std::regex_search(line, match, CONTEXT_LINE_MATCH)) {
      if (!currentFile.size()) {
        std::cout << line;
        return;
      }

      // Context lines aren't matches, so they stay out of the quickfix list
      let lnum = std::stoi(match.str(1));
      addAlias(currentFile, std::make_pair(lnum, 1), line);
    } else {
      if (wasBlockStart && !isBlank(line) &&
          std::regex_search(line, match, FILE_REGEX)) {
        currentFile = match.str(1);
        rstrip(currentFile);
      }

      std::cout << line;
    }
  };

  let status = cmd.run(args, [&](const std::string &line) {
    std::smatch match;
    if (!cmd.includeFiles()) {
      if (output == Output::Unknown) {
        let isPath = std::regex_search(line, PATH_LINE_REGEX);
        if (!heldLine && isPath) {
          heldLine = line;
          return;
        }

        let isList = heldLine && (isPath || isBlank(line));
        output = isList ? Output::FileList : Output::Results;
        if (heldLine)
          handleSearchLine(*std::exchange(heldLine, std::nullopt));
      }

      handleSearchLine(line);
    } else if (cmd.cmd_id() == "git-status") {
      if (line.starts_with("##")) {
        std::cout << line;
        return;
      }

      addFileAlias(parseGitStatusPath(stripAnsi(line).substr(3)), line);
    } else if (cmd.cmd_id() == "ls") {
      if (aliasIndex == 1 && line.starts_with("total")) {
        // ls -l shows a total first
        // probably broken if there's only 1 file called "total"
        std::cout << line;
        return;
      }

      std::string file = stripAnsi(line);
      rstrip(file);
      stripLsClassifier(file);

      file = file.substr(file.find_last_of(' ') + 1);
      addFileAlias(file, line);
    } else if (std::regex_search(line, match, FILE_REGEX)) {
      std::string path = match.str(1);
      rstrip(path);
      addFileAlias(path, line);
    } else {
      std::cout << line;
    }

    // Force write in case of ctrl-c
    os.flush();
  });

  // A single line of output is a path with no results below it
  if (heldLine) {
    output = Output::FileList;
    handleSearchLine(*heldLine);
  }

  return status;
}

[[nodiscard]] static int runStdinAndWriteFile(std::string outputFile) {
  int aliasIndex = 1;
  std::ofstream os(outputFile);
  std::ofstream qfOS(QF_FILE);

  os << aliasForCommand("all", vimEditCommand(QF_FILE, std::nullopt, "-q "))
     << std::endl;

  std::string line;
  while (std::getline(std::cin, line)) {
    std::string path = stripAnsi(line);
    rstrip(path);
    if (path.empty()) {
      std::cout << line << std::endl;
      continue;
    }

    qfOS << formatQFLine(path, 1, 1, "") << std::endl;
    printAliasedLine(aliasIndex, line + "\n");

    let editCmd = vimEditCommand(path, std::nullopt);
    os << aliasForCommand(aliasIndex, editCmd) << std::endl;
    if (isZSH()) {
      writeGlobalAliases(os, aliasIndex, path);
    }

    ++aliasIndex;
    os.flush();
  }

  if (std::cin.bad())
    return 1;

  return 0;
}

[[noreturn]] static void helpAndExit() {
  std::stringstream cmdNames;
  cmdNames << "[";
  for (auto cmd : COMMANDS)
    cmdNames << cmd.cmd_id() << "|";

  cmdNames.seekp(-1, cmdNames.cur);
  cmdNames << ']';

  std::cerr << "Usage: tag [--alias-file FILE] " << cmdNames.str() << " ARGS"
            << std::endl;
  std::exit(127);
}

[[nodiscard]] static std::string popFirst(std::deque<std::string> &queue) {
  if (queue.empty())
    helpAndExit();

  auto element = queue.front();
  queue.pop_front();
  return element;
}

int main(int argc, char *argv[]) {
  std::deque<std::string> arguments(argv + 1, argv + argc);

  std::string argFile("/tmp/tag_aliases");
  if (!arguments.empty() && arguments.front() == "--alias-file") {
    arguments.pop_front();
    argFile = popFirst(arguments);
  }

  if (arguments.empty()) {
    if (!isatty(fileno(stdin)) &&
        std::cin.peek() != std::char_traits<char>::eof())
      return runStdinAndWriteFile(argFile);

    helpAndExit();
  }

  let cmdString = popFirst(arguments);
  let *command =
      std::find_if(COMMANDS.begin(), COMMANDS.end(), [&cmdString](auto &cmd) {
        return cmdString == cmd.cmd_id();
      });

  if (command == COMMANDS.end())
    helpAndExit();

  std::stringstream joinedArgs;
  for (auto arg : arguments) {
    joinedArgs << std::quoted(arg) << " ";
  }

  let args = joinedArgs.str();
  let isPiped = !isatty(fileno(stdout));
  if (isPiped && std::getenv("SKIP_PIPE_FILTERING") == nullptr)
    return command->runWithoutDefaultArgs(args);

  return runAndWriteFile(*command, argFile, args);
}
