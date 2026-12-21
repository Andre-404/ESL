#include "files.h"
#include <fstream>
#include <iterator>

string readFile(const std::filesystem::path& path) {
    std::ifstream file(path);
    return {std::istreambuf_iterator<char>(file), {}};
}
