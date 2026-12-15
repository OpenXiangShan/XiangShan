// 48 路树根 bit46，低 32 路使用 [30:0]，高 16 路使用 [45:31]。
// 节点值指向较旧的子树，访问后只翻转路径指向，不能按 64 路补空叶。
function automatic logic [5:0] victim(input plru_t state);
    int base, node, span;
    base = state[46] ? 32 : 0;
    node = state[46] ? 45 : 30;
    span = state[46] ? 16 : 32;
    while (span > 1) begin
        span = span / 2;
        if (state[node]) begin
            base += span;
            node -= 1;
        end else node -= span;
    end
    return base[5:0];
endfunction

function automatic plru_t touch(input plru_t state, input logic [5:0] way_id);
    plru_t updated;
    int node, span;
    updated = state;
    updated[46] = !way_id[5];
    node = way_id[5] ? 45 : 30;
    span = way_id[5] ? 16 : 32;
    while (span > 1) begin
        span = span / 2;
        if ((int'(way_id) & span) != 0) begin
            updated[node] = 0;
            node -= 1;
        end else begin
            updated[node] = 1;
            node -= span;
        end
    end
    return updated;
endfunction
