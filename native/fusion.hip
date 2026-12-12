// Included inside namespace flung by taps.lisp.
static void fused_measure(Engine &engine, Cache &cache, const std::vector<int> &ids, int depth) {
    if (depth != 34) throw std::runtime_error("Expected a depth-34 request");
    const int n = int(ids.size());
    cache.pad = T - n;
    cache.first = n;
    std::array<float, 4*D> row;
    const auto start = Engine::sync();
    check(hipMemcpy(engine.ids.data, ids.data(), n*sizeof(int), hipMemcpyHostToDevice));
    engine.forward<4>(cache, 0, n, 0, 0, 0, depth);
    check(hipMemcpy(row.data(), engine.taps.data, sizeof(row), hipMemcpyDeviceToHost));
    const auto us = std::chrono::duration_cast<std::chrono::microseconds>(Engine::sync()-start);

    // Check all three slices against separate forwards on the first request.
    static bool checked = false;
    if (!checked) {
        std::array<float, D> reference;
        int offset = 0;
        for (int d : {12, 22, 34}) {
            engine.forward<4>(cache, 0, n, 0, 0, 0, d);
            check(hipMemcpy(reference.data(), engine.x.data + (n-1)*D, sizeof(reference), hipMemcpyDeviceToHost));
            if (std::memcmp(reference.data(), row.data()+offset, sizeof(reference)))
                throw std::runtime_error("Fused and separate states differ");
            offset += D;
        }
        checked = true;
    }

    // Five printable base-85 digits per IEEE binary32 word, most significant first.
    std::string payload(5*row.size(), '!');
    for (size_t j = 0; j < row.size(); ++j) {
        if (!std::isfinite(row[j])) throw std::runtime_error("Nonfinite hidden state");
        uint32_t bits;
        std::memcpy(&bits, &row[j], sizeof(bits));
        for (int k = 4; k >= 0; --k, bits /= 85) payload[j*5+k] += bits % 85;
    }
    uint32_t hash = 2166136261u;
    for (int id : ids) hash = (hash ^ uint32_t(id)) * 16777619u;
    std::cout << hash << ' ' << us.count() << ' ' << payload << '\n';
}
} // namespace flung
