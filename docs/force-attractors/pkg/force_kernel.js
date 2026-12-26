let wasm;

function getArrayF32FromWasm0(ptr, len) {
    ptr = ptr >>> 0;
    return getFloat32ArrayMemory0().subarray(ptr / 4, ptr / 4 + len);
}

function getArrayF64FromWasm0(ptr, len) {
    ptr = ptr >>> 0;
    return getFloat64ArrayMemory0().subarray(ptr / 8, ptr / 8 + len);
}

let cachedDataViewMemory0 = null;
function getDataViewMemory0() {
    if (cachedDataViewMemory0 === null || cachedDataViewMemory0.buffer.detached === true || (cachedDataViewMemory0.buffer.detached === undefined && cachedDataViewMemory0.buffer !== wasm.memory.buffer)) {
        cachedDataViewMemory0 = new DataView(wasm.memory.buffer);
    }
    return cachedDataViewMemory0;
}

let cachedFloat32ArrayMemory0 = null;
function getFloat32ArrayMemory0() {
    if (cachedFloat32ArrayMemory0 === null || cachedFloat32ArrayMemory0.byteLength === 0) {
        cachedFloat32ArrayMemory0 = new Float32Array(wasm.memory.buffer);
    }
    return cachedFloat32ArrayMemory0;
}

let cachedFloat64ArrayMemory0 = null;
function getFloat64ArrayMemory0() {
    if (cachedFloat64ArrayMemory0 === null || cachedFloat64ArrayMemory0.byteLength === 0) {
        cachedFloat64ArrayMemory0 = new Float64Array(wasm.memory.buffer);
    }
    return cachedFloat64ArrayMemory0;
}

function getStringFromWasm0(ptr, len) {
    ptr = ptr >>> 0;
    return decodeText(ptr, len);
}

let cachedUint32ArrayMemory0 = null;
function getUint32ArrayMemory0() {
    if (cachedUint32ArrayMemory0 === null || cachedUint32ArrayMemory0.byteLength === 0) {
        cachedUint32ArrayMemory0 = new Uint32Array(wasm.memory.buffer);
    }
    return cachedUint32ArrayMemory0;
}

let cachedUint8ArrayMemory0 = null;
function getUint8ArrayMemory0() {
    if (cachedUint8ArrayMemory0 === null || cachedUint8ArrayMemory0.byteLength === 0) {
        cachedUint8ArrayMemory0 = new Uint8Array(wasm.memory.buffer);
    }
    return cachedUint8ArrayMemory0;
}

function passArray32ToWasm0(arg, malloc) {
    const ptr = malloc(arg.length * 4, 4) >>> 0;
    getUint32ArrayMemory0().set(arg, ptr / 4);
    WASM_VECTOR_LEN = arg.length;
    return ptr;
}

function passArray8ToWasm0(arg, malloc) {
    const ptr = malloc(arg.length * 1, 1) >>> 0;
    getUint8ArrayMemory0().set(arg, ptr / 1);
    WASM_VECTOR_LEN = arg.length;
    return ptr;
}

function passArrayF32ToWasm0(arg, malloc) {
    const ptr = malloc(arg.length * 4, 4) >>> 0;
    getFloat32ArrayMemory0().set(arg, ptr / 4);
    WASM_VECTOR_LEN = arg.length;
    return ptr;
}

function passArrayF64ToWasm0(arg, malloc) {
    const ptr = malloc(arg.length * 8, 8) >>> 0;
    getFloat64ArrayMemory0().set(arg, ptr / 8);
    WASM_VECTOR_LEN = arg.length;
    return ptr;
}

function passStringToWasm0(arg, malloc, realloc) {
    if (realloc === undefined) {
        const buf = cachedTextEncoder.encode(arg);
        const ptr = malloc(buf.length, 1) >>> 0;
        getUint8ArrayMemory0().subarray(ptr, ptr + buf.length).set(buf);
        WASM_VECTOR_LEN = buf.length;
        return ptr;
    }

    let len = arg.length;
    let ptr = malloc(len, 1) >>> 0;

    const mem = getUint8ArrayMemory0();

    let offset = 0;

    for (; offset < len; offset++) {
        const code = arg.charCodeAt(offset);
        if (code > 0x7F) break;
        mem[ptr + offset] = code;
    }
    if (offset !== len) {
        if (offset !== 0) {
            arg = arg.slice(offset);
        }
        ptr = realloc(ptr, len, len = offset + arg.length * 3, 1) >>> 0;
        const view = getUint8ArrayMemory0().subarray(ptr + offset, ptr + len);
        const ret = cachedTextEncoder.encodeInto(arg, view);

        offset += ret.written;
        ptr = realloc(ptr, len, offset, 1) >>> 0;
    }

    WASM_VECTOR_LEN = offset;
    return ptr;
}

let cachedTextDecoder = new TextDecoder('utf-8', { ignoreBOM: true, fatal: true });
cachedTextDecoder.decode();
const MAX_SAFARI_DECODE_BYTES = 2146435072;
let numBytesDecoded = 0;
function decodeText(ptr, len) {
    numBytesDecoded += len;
    if (numBytesDecoded >= MAX_SAFARI_DECODE_BYTES) {
        cachedTextDecoder = new TextDecoder('utf-8', { ignoreBOM: true, fatal: true });
        cachedTextDecoder.decode();
        numBytesDecoded = len;
    }
    return cachedTextDecoder.decode(getUint8ArrayMemory0().subarray(ptr, ptr + len));
}

const cachedTextEncoder = new TextEncoder();

if (!('encodeInto' in cachedTextEncoder)) {
    cachedTextEncoder.encodeInto = function (arg, view) {
        const buf = cachedTextEncoder.encode(arg);
        view.set(buf);
        return {
            read: arg.length,
            written: buf.length
        };
    }
}

let WASM_VECTOR_LEN = 0;

const SimulationFinalization = (typeof FinalizationRegistry === 'undefined')
    ? { register: () => {}, unregister: () => {} }
    : new FinalizationRegistry(ptr => wasm.__wbg_simulation_free(ptr >>> 0, 1));

/**
 * Force simulation state
 *
 * Memory layout (all f32):
 * - positions: [x0, y0, x1, y1, ...] - length = n * 2
 * - velocities: [vx0, vy0, vx1, vy1, ...] - length = n * 2
 * - links: [source0, target0, source1, target1, ...] - u32 indices
 */
export class Simulation {
    __destroy_into_raw() {
        const ptr = this.__wbg_ptr;
        this.__wbg_ptr = 0;
        SimulationFinalization.unregister(this);
        return ptr;
    }
    free() {
        const ptr = this.__destroy_into_raw();
        wasm.__wbg_simulation_free(ptr, 0);
    }
    /**
     * Add a centering force. Returns its id.
     * @param {number} x
     * @param {number} y
     * @param {number} strength
     * @returns {number}
     */
    add_center(x, y, strength) {
        const ret = wasm.simulation_add_center(this.__wbg_ptr, x, y, strength);
        return ret >>> 0;
    }
    /**
     * Add a radial force: pull nodes toward a circle of the given radius
     * around (x, y). Returns its id.
     * @param {number} radius
     * @param {number} x
     * @param {number} y
     * @param {number} strength
     * @returns {number}
     */
    add_radial(radius, x, y, strength) {
        const ret = wasm.simulation_add_radial(this.__wbg_ptr, radius, x, y, strength);
        return ret >>> 0;
    }
    /**
     * Run a single simulation tick with debug logging
     * @returns {number}
     */
    debug_tick() {
        const ret = wasm.simulation_debug_tick(this.__wbg_ptr);
        return ret;
    }
    /**
     * Check if simulation is still running
     * @returns {boolean}
     */
    is_running() {
        const ret = wasm.simulation_is_running(this.__wbg_ptr);
        return ret !== 0;
    }
    /**
     * Get link count
     * @returns {number}
     */
    link_count() {
        const ret = wasm.simulation_link_count(this.__wbg_ptr);
        return ret >>> 0;
    }
    /**
     * Get node count
     * @returns {number}
     */
    node_count() {
        const ret = wasm.simulation_node_count(this.__wbg_ptr);
        return ret >>> 0;
    }
    /**
     * Unfix a node
     * @param {number} index
     */
    unfix_node(index) {
        wasm.simulation_unfix_node(this.__wbg_ptr, index);
    }
    /**
     * Add a collision force. Returns its id.
     * @param {number} radius
     * @param {number} strength
     * @param {number} iterations
     * @returns {number}
     */
    add_collide(radius, strength, iterations) {
        const ret = wasm.simulation_add_collide(this.__wbg_ptr, radius, strength, iterations);
        return ret >>> 0;
    }
    /**
     * Add a force pulling nodes toward an x coordinate. Returns its id.
     * @param {number} target
     * @param {number} strength
     * @returns {number}
     */
    add_force_x(target, strength) {
        const ret = wasm.simulation_add_force_x(this.__wbg_ptr, target, strength);
        return ret >>> 0;
    }
    /**
     * Add a force pulling nodes toward a y coordinate. Returns its id.
     * @param {number} target
     * @param {number} strength
     * @returns {number}
     */
    add_force_y(target, strength) {
        const ret = wasm.simulation_add_force_y(this.__wbg_ptr, target, strength);
        return ret >>> 0;
    }
    /**
     * Add a force pulling each node toward its own target point (set the
     * targets with `set_force_targets_xy`; until then it does nothing).
     * Per node: v += (target - position) * strength * alpha. Returns its id.
     * @param {number} strength
     * @returns {number}
     */
    add_towards(strength) {
        const ret = wasm.simulation_add_towards(this.__wbg_ptr, strength);
        return ret >>> 0;
    }
    /**
     * Number of forces in the force list
     * @returns {number}
     */
    force_count() {
        const ret = wasm.simulation_force_count(this.__wbg_ptr);
        return ret >>> 0;
    }
    /**
     * Add a group cohesion force: each node is pulled toward the centroid
     * of its group (set the groups with `set_force_groups`). Returns its id.
     * @param {number} strength
     * @returns {number}
     */
    add_cohesion(strength) {
        const ret = wasm.simulation_add_cohesion(this.__wbg_ptr, strength);
        return ret >>> 0;
    }
    /**
     * Remove every force from the force list. The built-in slots are not
     * affected; turn those off with `enable_forces_all`.
     */
    clear_forces() {
        wasm.simulation_clear_forces(this.__wbg_ptr);
    }
    /**
     * Enable/disable forces (original 3)
     * @param {boolean} many_body
     * @param {boolean} links
     * @param {boolean} center
     */
    enable_force(many_body, links, center) {
        wasm.simulation_enable_force(this.__wbg_ptr, many_body, links, center);
    }
    /**
     * Rewind the random stream used to separate coincident nodes to its
     * initial state.
     */
    reset_random() {
        wasm.simulation_reset_random(this.__wbg_ptr);
    }
    /**
     * Set a single node's position
     * @param {number} index
     * @param {number} x
     * @param {number} y
     */
    set_position(index, x, y) {
        wasm.simulation_set_position(this.__wbg_ptr, index, x, y);
    }
    /**
     * Set a single node's velocity
     * @param {number} index
     * @param {number} vx
     * @param {number} vy
     */
    set_velocity(index, vx, vy) {
        wasm.simulation_set_velocity(this.__wbg_ptr, index, vx, vy);
    }
    /**
     * Add a many-body (charge) force. Returns its id in the force list.
     * @param {number} strength
     * @param {number} theta
     * @param {number} dist_min
     * @param {number} dist_max
     * @returns {number}
     */
    add_many_body(strength, theta, dist_min, dist_max) {
        const ret = wasm.simulation_add_many_body(this.__wbg_ptr, strength, theta, dist_min, dist_max);
        return ret >>> 0;
    }
    /**
     * Get all positions as a flat array (for copying to JS)
     * @returns {Float32Array}
     */
    get_positions() {
        const ret = wasm.simulation_get_positions(this.__wbg_ptr);
        var v1 = getArrayF32FromWasm0(ret[0], ret[1]).slice();
        wasm.__wbindgen_free(ret[0], ret[1] * 4, 4);
        return v1;
    }
    /**
     * Get pointer to positions array (for reading from JS)
     * @returns {number}
     */
    positions_ptr() {
        const ret = wasm.simulation_positions_ptr(this.__wbg_ptr);
        return ret >>> 0;
    }
    /**
     * Set the alpha below which the simulation counts as finished
     * @param {number} alpha_min
     */
    set_alpha_min(alpha_min) {
        wasm.simulation_set_alpha_min(this.__wbg_ptr, alpha_min);
    }
    /**
     * Set every position from [x0, y0, x1, y1, ...]. A node given a NaN
     * coordinate gets its phyllotaxis position instead, as in d3.
     * @param {Float32Array} positions
     */
    set_positions(positions) {
        const ptr0 = passArrayF32ToWasm0(positions, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        wasm.simulation_set_positions(this.__wbg_ptr, ptr0, len0);
    }
    /**
     * Get all velocities as a flat array (for copying to JS)
     * @returns {Float32Array}
     */
    get_velocities() {
        const ret = wasm.simulation_get_velocities(this.__wbg_ptr);
        var v1 = getArrayF32FromWasm0(ret[0], ret[1]).slice();
        wasm.__wbindgen_free(ret[0], ret[1] * 4, 4);
        return v1;
    }
    /**
     * Kinetic energy after the last tick, taking every node to have unit
     * mass: the sum over nodes of (vx^2 + vy^2) / 2, where the velocity is
     * the displacement the node made in that tick's integration. Summed in
     * f64. Falls toward 0 as the layout settles.
     * @returns {number}
     */
    kinetic_energy() {
        const ret = wasm.simulation_kinetic_energy(this.__wbg_ptr);
        return ret;
    }
    /**
     * Give a directional constraint one gap per link, in the order of
     * `set_links`. Returns false for any other force.
     * @param {number} id
     * @param {Float32Array} gaps
     * @returns {boolean}
     */
    set_force_gaps(id, gaps) {
        const ptr0 = passArrayF32ToWasm0(gaps, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        const ret = wasm.simulation_set_force_gaps(this.__wbg_ptr, id, ptr0, len0);
        return ret !== 0;
    }
    /**
     * Filter a force by node: one byte per node, 0 = the node has strength
     * 0 under this force. For x, y and radial that means the force leaves
     * the node alone; for many-body it means the node exerts no charge but
     * is still pushed by the others (the D3 kernel's filtered many-body
     * does the same). Towards and cohesion take a mask too. Returns false
     * for forces without a per-node strength (link, center, collide,
     * rect-collide, containment, directional).
     * @param {number} id
     * @param {Uint8Array} mask
     * @returns {boolean}
     */
    set_force_mask(id, mask) {
        const ptr0 = passArray8ToWasm0(mask, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        const ret = wasm.simulation_set_force_mask(this.__wbg_ptr, id, ptr0, len0);
        return ret !== 0;
    }
    /**
     * Set the number of nodes and resize arrays. Every position is reset
     * to the phyllotaxis pattern; velocities and fixed coordinates keep
     * their values by index. Per-node arrays given to forces are not
     * resized: set them again.
     * @param {number} n
     */
    set_node_count(n) {
        wasm.simulation_set_node_count(this.__wbg_ptr, n);
    }
    /**
     * Set every velocity from [vx0, vy0, vx1, vy1, ...]. NaN becomes 0.
     * @param {Float32Array} velocities
     */
    set_velocities(velocities) {
        const ptr0 = passArrayF32ToWasm0(velocities, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        wasm.simulation_set_velocities(this.__wbg_ptr, ptr0, len0);
    }
    /**
     * Get pointer to velocities array
     * @returns {number}
     */
    velocities_ptr() {
        const ret = wasm.simulation_velocities_ptr(this.__wbg_ptr);
        return ret >>> 0;
    }
    /**
     * Add a containment force. It has no regions yet: add them with
     * `containment_add_rect` / `_circle` / `_polygon`. Every node is kept in
     * region 0 unless `set_force_regions` assigns regions per node; node
     * radii come from `set_force_radii` (default 0). `strength` steers
     * nodes back in before integration (0 turns that off); `hard` also
     * clamps positions into the region after integration. Returns its id.
     * @param {number} strength
     * @param {boolean} hard
     * @returns {number}
     */
    add_containment(strength, hard) {
        const ret = wasm.simulation_add_containment(this.__wbg_ptr, strength, hard);
        return ret >>> 0;
    }
    /**
     * Add a directional link constraint over the simulation's links: each
     * link's target is pushed to be at least `gap` beyond its source along
     * the axis (normalised here; (0, 1) is "below" in screen coordinates).
     * Per-link gaps with `set_force_gaps`, per-link strengths with
     * `set_force_strengths`. Returns its id.
     * @param {number} gap
     * @param {number} axis_x
     * @param {number} axis_y
     * @param {number} strength
     * @param {number} iterations
     * @returns {number}
     */
    add_directional(gap, axis_x, axis_y, strength, iterations) {
        const ret = wasm.simulation_add_directional(this.__wbg_ptr, gap, axis_x, axis_y, strength, iterations);
        return ret >>> 0;
    }
    /**
     * Configure link force
     * @param {number} distance
     * @param {number} strength
     * @param {number} iterations
     */
    configure_links(distance, strength, iterations) {
        wasm.simulation_configure_links(this.__wbg_ptr, distance, strength, iterations);
    }
    /**
     * Set alpha decay rate
     * @param {number} decay
     */
    set_alpha_decay(decay) {
        wasm.simulation_set_alpha_decay(this.__wbg_ptr, decay);
    }
    /**
     * Give a force one radius per node (collide, radial, containment).
     * Returns false for any other force.
     * @param {number} id
     * @param {Float32Array} radii
     * @returns {boolean}
     */
    set_force_radii(id, radii) {
        const ptr0 = passArrayF32ToWasm0(radii, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        const ret = wasm.simulation_set_force_radii(this.__wbg_ptr, id, ptr0, len0);
        return ret !== 0;
    }
    /**
     * Add a rectangle collision force: nodes are axis-aligned rectangles
     * with the given half-width and half-height, pushed apart along the
     * axis of least overlap. Returns its id.
     * @param {number} half_width
     * @param {number} half_height
     * @param {number} strength
     * @param {number} iterations
     * @returns {number}
     */
    add_rect_collide(half_width, half_height, strength, iterations) {
        const ret = wasm.simulation_add_rect_collide(this.__wbg_ptr, half_width, half_height, strength, iterations);
        return ret >>> 0;
    }
    /**
     * Remove a force's node filter.
     * @param {number} id
     */
    clear_force_mask(id) {
        wasm.simulation_clear_force_mask(this.__wbg_ptr, id);
    }
    /**
     * Configure center force
     * @param {number} x
     * @param {number} y
     * @param {number} strength
     */
    configure_center(x, y, strength) {
        wasm.simulation_configure_center(this.__wbg_ptr, x, y, strength);
    }
    /**
     * The largest change in any node's step between the last two ticks:
     * with s(t) a node's change of position in tick t, everything included,
     * the largest |s(last) - s(the one before)| over the nodes. It is the
     * acceleration the node actually underwent, in distance per tick per
     * tick. 0 until two ticks have been made since the simulation was
     * created, restored or resized.
     *
     * This is what `max_displacement` and `kinetic_energy` cannot see. A
     * node on a spring is momentarily still at the far end of every swing,
     * and if the nodes swing in step all of them are still at once: both of
     * those measures vanish there, far from rest. The acceleration does
     * not: at the end of a swing it is at its largest. Conversely a node
     * crossing its resting place at speed has no acceleration but a large
     * step. A simulation is at rest when both are small: see `settled`.
     *
     * It is measured from positions, not from the forces, so it is right
     * whatever moved the node: a node held against a hard region by a force
     * that keeps pushing has a net force but no acceleration, and counts as
     * at rest, which it is.
     * @returns {number}
     */
    max_acceleration() {
        const ret = wasm.simulation_max_acceleration(this.__wbg_ptr);
        return ret;
    }
    /**
     * The furthest any node moved in the last tick: the largest distance
     * between a node's position when the tick began and when it ended,
     * everything included (forces, centering, clamps, pins). 0 before the
     * first tick and straight after `restore` or a change of node count.
     * @returns {number}
     */
    max_displacement() {
        const ret = wasm.simulation_max_displacement(this.__wbg_ptr);
        return ret;
    }
    /**
     * Set the alpha the simulation cools toward
     * @param {number} alpha_target
     */
    set_alpha_target(alpha_target) {
        wasm.simulation_set_alpha_target(this.__wbg_ptr, alpha_target);
    }
    /**
     * Give a cohesion, many-body or rectangle collision force one group id per node
     * (0xFFFFFFFF, or past the end of the array: in no group). Returns
     * false for any other force.
     * @param {number} id
     * @param {Uint32Array} groups
     * @returns {boolean}
     */
    set_force_groups(id, groups) {
        const ptr0 = passArray32ToWasm0(groups, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        const ret = wasm.simulation_set_force_groups(this.__wbg_ptr, id, ptr0, len0);
        return ret !== 0;
    }
    /**
     * Configure forceCollide - collision detection
     * @param {number} radius
     * @param {number} strength
     * @param {number} iterations
     */
    configure_collide(radius, strength, iterations) {
        wasm.simulation_configure_collide(this.__wbg_ptr, radius, strength, iterations);
    }
    /**
     * Configure forceX - pulls nodes toward an x position
     * @param {number} target
     * @param {number} strength
     */
    configure_force_x(target, strength) {
        wasm.simulation_configure_force_x(this.__wbg_ptr, target, strength);
    }
    /**
     * Configure forceY - pulls nodes toward a y position
     * @param {number} target
     * @param {number} strength
     */
    configure_force_y(target, strength) {
        wasm.simulation_configure_force_y(this.__wbg_ptr, target, strength);
    }
    /**
     * Enable/disable all forces
     * @param {boolean} many_body
     * @param {boolean} links
     * @param {boolean} center
     * @param {boolean} force_x
     * @param {boolean} force_y
     * @param {boolean} collide
     */
    enable_forces_all(many_body, links, center, force_x, force_y, collide) {
        wasm.simulation_enable_forces_all(this.__wbg_ptr, many_body, links, center, force_x, force_y, collide);
    }
    /**
     * Assign each node a region of a containment force by index
     * (0xFFFFFFFF, or an index with no region, or past the end of the
     * array: the node is free). Returns false for any other force.
     * @param {number} id
     * @param {Uint32Array} regions
     * @returns {boolean}
     */
    set_force_regions(id, regions) {
        const ptr0 = passArray32ToWasm0(regions, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        const ret = wasm.simulation_set_force_regions(this.__wbg_ptr, id, ptr0, len0);
        return ret !== 0;
    }
    /**
     * Give a force one target coordinate per node (x, y). A NaN target
     * leaves that node alone. Returns false for any other force.
     * @param {number} id
     * @param {Float32Array} targets
     * @returns {boolean}
     */
    set_force_targets(id, targets) {
        const ptr0 = passArrayF32ToWasm0(targets, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        const ret = wasm.simulation_set_force_targets(this.__wbg_ptr, id, ptr0, len0);
        return ret !== 0;
    }
    /**
     * Filter a collide force by node: one byte per node, 0 (or past the end
     * of the array) = the node collides with nothing under this force.
     * `clear_force_mask` removes the filter. Returns false for any other
     * force. (`set_force_mask` still refuses a collide force, as it always
     * has: its masks mean "strength 0", and collide has no per-node
     * strength.)
     * @param {number} id
     * @param {Uint8Array} mask
     * @returns {boolean}
     */
    set_collide_filter(id, mask) {
        const ptr0 = passArray8ToWasm0(mask, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        const ret = wasm.simulation_set_collide_filter(this.__wbg_ptr, id, ptr0, len0);
        return ret !== 0;
    }
    /**
     * Set velocity decay (friction): the factor velocities are multiplied
     * by each tick.
     * @param {number} decay
     */
    set_velocity_decay(decay) {
        wasm.simulation_set_velocity_decay(this.__wbg_ptr, decay);
    }
    /**
     * Configure many-body force
     * @param {number} strength
     * @param {number} theta
     * @param {number} dist_min
     * @param {number} dist_max
     */
    configure_many_body(strength, theta, dist_min, dist_max) {
        wasm.simulation_configure_many_body(this.__wbg_ptr, strength, theta, dist_min, dist_max);
    }
    /**
     * Give a link force one rest length per link, in the order of
     * `set_links`. Returns false for any other force.
     * @param {number} id
     * @param {Float32Array} distances
     * @returns {boolean}
     */
    set_force_distances(id, distances) {
        const ptr0 = passArrayF32ToWasm0(distances, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        const ret = wasm.simulation_set_force_distances(this.__wbg_ptr, id, ptr0, len0);
        return ret !== 0;
    }
    /**
     * Give a force one strength per node (many-body, x, y, radial, towards,
     * cohesion) or one per link (link, directional). Returns false, changing
     * nothing, for a force whose strength is a single number (center,
     * collide, rect-collide, containment) or an unknown id.
     * @param {number} id
     * @param {Float32Array} strengths
     * @returns {boolean}
     */
    set_force_strengths(id, strengths) {
        const ptr0 = passArrayF32ToWasm0(strengths, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        const ret = wasm.simulation_set_force_strengths(this.__wbg_ptr, id, ptr0, len0);
        return ret !== 0;
    }
    /**
     * Restrict a many-body force by group: 0 = every pair (d3's), 1 = only
     * pairs in the same group, 2 = only pairs in different groups. Returns
     * false for any other force or any other number.
     * @param {number} id
     * @param {number} scope
     * @returns {boolean}
     */
    set_many_body_scope(id, scope) {
        const ret = wasm.simulation_set_many_body_scope(this.__wbg_ptr, id, scope);
        return ret !== 0;
    }
    /**
     * Add a rectangular region to a containment force. Returns the
     * region's index, or -1 if `id` is not a containment force.
     * @param {number} id
     * @param {number} x0
     * @param {number} y0
     * @param {number} x1
     * @param {number} y1
     * @returns {number}
     */
    containment_add_rect(id, x0, y0, x1, y1) {
        const ret = wasm.simulation_containment_add_rect(this.__wbg_ptr, id, x0, y0, x1, y1);
        return ret;
    }
    /**
     * Make a directional constraint hard: after integration its links are
     * projected so that the gap asked for is the gap kept (HARD DIRECTIONAL
     * CONSTRAINT, on `Force::constrain`). The soft force still applies
     * unless its strength is 0. Returns false for any other force.
     * @param {number} id
     * @param {boolean} hard
     * @returns {boolean}
     */
    set_directional_hard(id, hard) {
        const ret = wasm.simulation_set_directional_hard(this.__wbg_ptr, id, hard);
        return ret !== 0;
    }
    /**
     * Give a towards force its targets, [tx0, ty0, tx1, ty1, ...]. A node
     * with a NaN in its target, or past the end of the array, is left
     * alone. Calling this again with an array of the same length overwrites
     * the targets in place (no allocation), so targets can be replaced
     * every tick. Returns false for any other force.
     * @param {number} id
     * @param {Float32Array} targets
     * @returns {boolean}
     */
    set_force_targets_xy(id, targets) {
        const ptr0 = passArrayF32ToWasm0(targets, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        const ret = wasm.simulation_set_force_targets_xy(this.__wbg_ptr, id, ptr0, len0);
        return ret !== 0;
    }
    /**
     * Give a rectangle collision force one half-width per node, or a
     * containment force the half-width of each node's body (default 0: a
     * circle of its radius). Returns false for any other force.
     * @param {number} id
     * @param {Float32Array} half_widths
     * @returns {boolean}
     */
    set_force_half_widths(id, half_widths) {
        const ptr0 = passArrayF32ToWasm0(half_widths, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        const ret = wasm.simulation_set_force_half_widths(this.__wbg_ptr, id, ptr0, len0);
        return ret !== 0;
    }
    /**
     * Add a circular region to a containment force. Returns the region's
     * index, or -1 if `id` is not a containment force.
     * @param {number} id
     * @param {number} x
     * @param {number} y
     * @param {number} radius
     * @returns {number}
     */
    containment_add_circle(id, x, y, radius) {
        const ret = wasm.simulation_containment_add_circle(this.__wbg_ptr, id, x, y, radius);
        return ret;
    }
    /**
     * Give a rectangle collision force one half-height per node, or a
     * containment force the half-height of each node's body. Returns false
     * for any other force.
     * @param {number} id
     * @param {Float32Array} half_heights
     * @returns {boolean}
     */
    set_force_half_heights(id, half_heights) {
        const ptr0 = passArrayF32ToWasm0(half_heights, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        const ret = wasm.simulation_set_force_half_heights(this.__wbg_ptr, id, ptr0, len0);
        return ret !== 0;
    }
    /**
     * Restrict a rectangle collision by group (set the groups with
     * `set_force_groups`): 0 = every pair, 1 = only two nodes of the same
     * group, 2 = only two nodes not of the same group. A node filter is set
     * with `set_collide_filter`. Returns false for any other force or any
     * other number.
     * @param {number} id
     * @param {number} pairs
     * @returns {boolean}
     */
    set_rect_collide_pairs(id, pairs) {
        const ret = wasm.simulation_set_rect_collide_pairs(this.__wbg_ptr, id, pairs);
        return ret !== 0;
    }
    /**
     * Set the share of its velocity a node keeps from one tick to the next
     * (0.6 by default: d3's `velocityDecay` of 0.4). The same setting as
     * `set_velocity_decay`, under the name that says which way it runs.
     * @param {number} retention
     */
    set_velocity_retention(retention) {
        wasm.simulation_set_velocity_decay(this.__wbg_ptr, retention);
    }
    /**
     * Add a convex polygon region, [x0, y0, x1, y1, ...] in either winding,
     * to a containment force. Returns the region's index, or -1 if `id` is
     * not a containment force.
     * @param {number} id
     * @param {Float32Array} vertices
     * @returns {number}
     */
    containment_add_polygon(id, vertices) {
        const ptr0 = passArrayF32ToWasm0(vertices, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        const ret = wasm.simulation_containment_add_polygon(this.__wbg_ptr, id, ptr0, len0);
        return ret;
    }
    /**
     * Make a collide force's strength follow alpha (strength * alpha) or,
     * with false, be d3's again (the default). Returns false for any other
     * force.
     * @param {number} id
     * @param {boolean} scaled
     * @returns {boolean}
     */
    set_collide_alpha_scaled(id, scaled) {
        const ret = wasm.simulation_set_collide_alpha_scaled(this.__wbg_ptr, id, scaled);
        return ret !== 0;
    }
    /**
     * What a rectangle pushed from both sides does: false (the default), it
     * stays where the pushes cancel; true, it goes through one side (THE
     * SQUEEZE, on `apply_rect_collide`). Returns false for any other force.
     * @param {number} id
     * @param {boolean} through
     * @returns {boolean}
     */
    set_rect_collide_through(id, through) {
        const ret = wasm.simulation_set_rect_collide_through(this.__wbg_ptr, id, through);
        return ret !== 0;
    }
    /**
     * Create a new simulation with the given number of nodes
     * @param {number} n_nodes
     */
    constructor(n_nodes) {
        const ret = wasm.simulation_new(n_nodes);
        this.__wbg_ptr = ret >>> 0;
        SimulationFinalization.register(this, this.__wbg_ptr, this);
        return this;
    }
    /**
     * Run a single simulation tick
     * Returns the new alpha value
     * @returns {number}
     */
    tick() {
        const ret = wasm.simulation_tick(this.__wbg_ptr);
        return ret;
    }
    /**
     * Reheat the simulation
     */
    reheat() {
        wasm.simulation_reheat(this.__wbg_ptr);
    }
    /**
     * Run multiple ticks
     * @param {number} n
     * @returns {number}
     */
    tick_n(n) {
        const ret = wasm.simulation_tick_n(this.__wbg_ptr, n);
        return ret;
    }
    /**
     * Put the simulation back in a state `snapshot` recorded. Returns
     * false, changing nothing, if the array is not a snapshot of this
     * version or its length does not match its node count. If the node
     * count differs from the current one the simulation is resized.
     * @param {Float64Array} snapshot
     * @returns {boolean}
     */
    restore(snapshot) {
        const ptr0 = passArrayF64ToWasm0(snapshot, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        const ret = wasm.simulation_restore(this.__wbg_ptr, ptr0, len0);
        return ret !== 0;
    }
    /**
     * Is the simulation at rest? True when, over the last two ticks, no
     * node moved further than `step` in a tick (`max_displacement`) and no
     * node's step changed by more than `acceleration` (`max_acceleration`).
     * False until two ticks have been made since the simulation was
     * created, restored or resized.
     *
     * It says what the last two ticks did. Changing a force, a target or a
     * position does not make it false until a tick has been made.
     *
     * What it promises. For a node held by a spring of stiffness k
     * (velocity += k * distance each tick) with velocity retention r, a
     * step below s and an acceleration below a put the node within
     * (a + (1 - r) * (s + a)) / (k * r) of where it will stop, and it does
     * not get further away afterwards. So stop on the first tick `settled`
     * is true. (While a swing is still dying away, a later tick can be
     * false again, by a hair: the two measures peak at different moments
     * of a swing.)
     * @param {number} step
     * @param {number} acceleration
     * @returns {boolean}
     */
    settled(step, acceleration) {
        const ret = wasm.simulation_settled(this.__wbg_ptr, step, acceleration);
        return ret !== 0;
    }
    /**
     * Fix a node at a position (like D3's fx/fy). Pass NaN for a
     * coordinate to leave that axis free.
     * @param {number} index
     * @param {number} x
     * @param {number} y
     */
    fix_node(index, x, y) {
        wasm.simulation_fix_node(this.__wbg_ptr, index, x, y);
    }
    /**
     * Everything that changes as the simulation runs, as one flat array:
     * [version, node count, alpha, alpha_min, alpha_decay, alpha_target,
     * velocity_decay, random stream state, positions (2n), velocities (2n),
     * fixed coordinates (2n, NaN = free)].
     *
     * `restore` on a simulation with the same forces and links, followed by
     * N ticks, gives exactly the positions that N more ticks would have
     * given here. Forces and links are configuration, not state, and are
     * not in the snapshot. (f64 holds every f32 and every u32 exactly.)
     * @returns {Float64Array}
     */
    snapshot() {
        const ret = wasm.simulation_snapshot(this.__wbg_ptr);
        var v1 = getArrayF64FromWasm0(ret[0], ret[1]).slice();
        wasm.__wbindgen_free(ret[0], ret[1] * 8, 8);
        return v1;
    }
    /**
     * Add a link (spring) force over the simulation's links. Returns its id.
     * @param {number} distance
     * @param {number} strength
     * @param {number} iterations
     * @returns {number}
     */
    add_links(distance, strength, iterations) {
        const ret = wasm.simulation_add_links(this.__wbg_ptr, distance, strength, iterations);
        return ret >>> 0;
    }
    /**
     * Get current alpha
     * @returns {number}
     */
    get_alpha() {
        const ret = wasm.simulation_get_alpha(this.__wbg_ptr);
        return ret;
    }
    /**
     * Set alpha (temperature)
     * @param {number} alpha
     */
    set_alpha(alpha) {
        wasm.simulation_set_alpha(this.__wbg_ptr, alpha);
    }
    /**
     * Set every node's fixed coordinates from [fx0, fy0, fx1, fy1, ...],
     * NaN meaning "free". Nodes past the end of the array are freed.
     * @param {Float32Array} fixed
     */
    set_fixed(fixed) {
        const ptr0 = passArrayF32ToWasm0(fixed, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        wasm.simulation_set_fixed(this.__wbg_ptr, ptr0, len0);
    }
    /**
     * Set links from a flat array of [source, target, source, target, ...]
     * of node indices. Shared by every link force.
     * @param {Uint32Array} links
     */
    set_links(links) {
        const ptr0 = passArray32ToWasm0(links, wasm.__wbindgen_malloc);
        const len0 = WASM_VECTOR_LEN;
        wasm.simulation_set_links(this.__wbg_ptr, ptr0, len0);
    }
}
if (Symbol.dispose) Simulation.prototype[Symbol.dispose] = Simulation.prototype.free;

/**
 * Initialize the WASM module (call once at startup)
 */
export function init() {
    wasm.init();
}

const EXPECTED_RESPONSE_TYPES = new Set(['basic', 'cors', 'default']);

async function __wbg_load(module, imports) {
    if (typeof Response === 'function' && module instanceof Response) {
        if (typeof WebAssembly.instantiateStreaming === 'function') {
            try {
                return await WebAssembly.instantiateStreaming(module, imports);
            } catch (e) {
                const validResponse = module.ok && EXPECTED_RESPONSE_TYPES.has(module.type);

                if (validResponse && module.headers.get('Content-Type') !== 'application/wasm') {
                    console.warn("`WebAssembly.instantiateStreaming` failed because your server does not serve Wasm with `application/wasm` MIME type. Falling back to `WebAssembly.instantiate` which is slower. Original error:\n", e);

                } else {
                    throw e;
                }
            }
        }

        const bytes = await module.arrayBuffer();
        return await WebAssembly.instantiate(bytes, imports);
    } else {
        const instance = await WebAssembly.instantiate(module, imports);

        if (instance instanceof WebAssembly.Instance) {
            return { instance, module };
        } else {
            return instance;
        }
    }
}

function __wbg_get_imports() {
    const imports = {};
    imports.wbg = {};
    imports.wbg.__wbg___wbindgen_throw_dd24417ed36fc46e = function(arg0, arg1) {
        throw new Error(getStringFromWasm0(arg0, arg1));
    };
    imports.wbg.__wbg_error_7534b8e9a36f1ab4 = function(arg0, arg1) {
        let deferred0_0;
        let deferred0_1;
        try {
            deferred0_0 = arg0;
            deferred0_1 = arg1;
            console.error(getStringFromWasm0(arg0, arg1));
        } finally {
            wasm.__wbindgen_free(deferred0_0, deferred0_1, 1);
        }
    };
    imports.wbg.__wbg_log_474e3574390f5e9a = function(arg0, arg1) {
        console.log(getStringFromWasm0(arg0, arg1));
    };
    imports.wbg.__wbg_new_8a6f238a6ece86ea = function() {
        const ret = new Error();
        return ret;
    };
    imports.wbg.__wbg_stack_0ed75d68575b0f3c = function(arg0, arg1) {
        const ret = arg1.stack;
        const ptr1 = passStringToWasm0(ret, wasm.__wbindgen_malloc, wasm.__wbindgen_realloc);
        const len1 = WASM_VECTOR_LEN;
        getDataViewMemory0().setInt32(arg0 + 4 * 1, len1, true);
        getDataViewMemory0().setInt32(arg0 + 4 * 0, ptr1, true);
    };
    imports.wbg.__wbindgen_init_externref_table = function() {
        const table = wasm.__wbindgen_externrefs;
        const offset = table.grow(4);
        table.set(0, undefined);
        table.set(offset + 0, undefined);
        table.set(offset + 1, null);
        table.set(offset + 2, true);
        table.set(offset + 3, false);
    };

    return imports;
}

function __wbg_finalize_init(instance, module) {
    wasm = instance.exports;
    __wbg_init.__wbindgen_wasm_module = module;
    cachedDataViewMemory0 = null;
    cachedFloat32ArrayMemory0 = null;
    cachedFloat64ArrayMemory0 = null;
    cachedUint32ArrayMemory0 = null;
    cachedUint8ArrayMemory0 = null;


    wasm.__wbindgen_start();
    return wasm;
}

function initSync(module) {
    if (wasm !== undefined) return wasm;


    if (typeof module !== 'undefined') {
        if (Object.getPrototypeOf(module) === Object.prototype) {
            ({module} = module)
        } else {
            console.warn('using deprecated parameters for `initSync()`; pass a single object instead')
        }
    }

    const imports = __wbg_get_imports();
    if (!(module instanceof WebAssembly.Module)) {
        module = new WebAssembly.Module(module);
    }
    const instance = new WebAssembly.Instance(module, imports);
    return __wbg_finalize_init(instance, module);
}

async function __wbg_init(module_or_path) {
    if (wasm !== undefined) return wasm;


    if (typeof module_or_path !== 'undefined') {
        if (Object.getPrototypeOf(module_or_path) === Object.prototype) {
            ({module_or_path} = module_or_path)
        } else {
            console.warn('using deprecated parameters for the initialization function; pass a single object instead')
        }
    }

    if (typeof module_or_path === 'undefined') {
        module_or_path = new URL('force_kernel_bg.wasm', import.meta.url);
    }
    const imports = __wbg_get_imports();

    if (typeof module_or_path === 'string' || (typeof Request === 'function' && module_or_path instanceof Request) || (typeof URL === 'function' && module_or_path instanceof URL)) {
        module_or_path = fetch(module_or_path);
    }

    const { instance, module } = await __wbg_load(await module_or_path, imports);

    return __wbg_finalize_init(instance, module);
}

export { initSync };
export default __wbg_init;
