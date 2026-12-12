// Compile against the FLUNG decoder from artix-inference.
#define main flung_decoder_main
#include "run.hip"
#undef main

namespace flung {
// Return the last prompt state at depth 1..34, or the first answer state at 35.
static void measure(Engine &engine, Cache &cache, const std::vector<int> &ids, int depth) {
    const int n = int(ids.size());
    cache.pad = T - n;
    cache.first = n;
    std::array<float, D> row;
    const auto start = Engine::sync();
    check(hipMemcpy(engine.ids.data, ids.data(), n*sizeof(int), hipMemcpyHostToDevice));
    engine.forward<4>(cache, 0, n, 0, 0, 0, std::min(depth, L));
    if (depth <= L) {
        check(hipMemcpy(row.data(), engine.x.data + (n-1)*D, D*sizeof(float), hipMemcpyDeviceToHost));
    } else {
        constexpr int block = 32;
        check(hipMemsetAsync(engine.hint.data, 0, block*D*sizeof(H)));
        engine.forward<4>(cache, n, block, 1, 1973);
        std::array<H, D> answer;
        check(hipMemcpy(answer.data(), engine.branch.data, D*sizeof(H), hipMemcpyDeviceToHost));
        std::copy(answer.begin(), answer.end(), row.begin());
    }
    const auto us = std::chrono::duration_cast<std::chrono::microseconds>(Engine::sync()-start);
    for (float x : row)
        if (!std::isfinite(x)) throw std::runtime_error("Nonfinite hidden state");
    uint32_t hash = 2166136261u;
    for (int id : ids) hash = (hash ^ uint32_t(id)) * 16777619u;
    std::cout << depth << ' ' << hash << ' ' << us.count();
    for (float x : row) std::cout << ' ' << x;
    std::cout << '\n';
}
} // namespace flung

int main(int argc, char **argv) try {
    using namespace flung;
    if (argc != 3 || std::getenv("FLUNG_CONTEXT") || std::getenv("FLUNG_TRACE"))
        throw std::runtime_error("Usage: probe fine.bin requests.ids (unset FLUNG_CONTEXT and FLUNG_TRACE)");
    Reader reader(argv[1]);
    Engine engine(reader);
    if (!engine.small_groups || engine.steps != 32 || engine.planes != 1)
        throw std::runtime_error("Expected a single plane, groups of four and 32 steps");
    Cache cache(T, 32, engine.options);
    std::ifstream file;
    if (std::strcmp(argv[2], "-") != 0) {
        file.open(argv[2]);
        if (!file) throw std::runtime_error("Cannot open input");
    }
    std::istream &input = file.is_open() ? static_cast<std::istream &>(file) : std::cin;
    std::cout.precision(9);
    std::cout.exceptions(std::ios::failbit | std::ios::badbit);
    std::string line;
    while (std::getline(input, line)) {
        std::istringstream in(line);
        int depth, id;
        if (!(in >> depth) || depth < 1 || depth > L+1)
            throw std::runtime_error("Invalid depth");
        std::vector<int> ids;
        while (in >> std::ws && !in.eof()) {
            if (!(in >> id) || id < 0 || id >= V || ids.size() >= T)
                throw std::runtime_error("Invalid token or prompt too long");
            ids.push_back(id);
        }
        if (ids.empty()) throw std::runtime_error("Missing prompt");
        measure(engine, cache, ids, depth);
        std::cout.flush();
    }
    if (!input.eof()) throw std::runtime_error("Cannot read input");
    return 0;
} catch (const std::exception &e) {
    std::cerr << e.what() << '\n';
    return 1;
}
