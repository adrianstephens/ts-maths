// Delaunay triangulation of points in the plane, by sweeping a convex hull out from a seed triangle (points taken in order of
// distance from its circumcentre) and flipping edges until each triangle's circumcircle is empty.

/** A triangulation: each triangle's three points, anticlockwise (y up), and for each of its half-edges (from triangles[h] to the
 *  next point of its triangle) the half-edge opposite it, or -1 on the hull */
export interface Triangulation {
	triangles:	Uint32Array;
	halfedges:	Int32Array;
	hull:		number[];		// the hull's points, anticlockwise
}

const GRID = 1 << 22;		// orientations of points on this grid are exact in doubles: their products need 2 * 23 + 1 bits

/**
 * The Delaunay triangulation of points given as x, y pairs. Their orientations are judged exactly, on a grid of 2^22 steps across
 * their extent, so points closer than a step are one (the later is left out), and collinear points never make a sliver.
 */
export function delaunay(coords: ArrayLike<number>): Triangulation {
	const	n	= coords.length >> 1;
	let		minX = Infinity, minY = Infinity, maxX = -Infinity, maxY = -Infinity;
	for (let i = 0; i < n; i++) {
		minX = Math.min(minX, coords[2 * i]);
		minY = Math.min(minY, coords[2 * i + 1]);
		maxX = Math.max(maxX, coords[2 * i]);
		maxY = Math.max(maxY, coords[2 * i + 1]);
	}
	const	step	= Math.max(maxX - minX, maxY - minY) / GRID || 1;
	const	X		= new Float64Array(n), Y = new Float64Array(n);
	for (let i = 0; i < n; i++) {
		X[i] = Math.round((coords[2 * i] - minX) / step);
		Y[i] = Math.round((coords[2 * i + 1] - minY) / step);
	}
	const	cross	= (a: number, b: number, c: number) => (X[b] - X[a]) * (Y[c] - Y[a]) - (Y[b] - Y[a]) * (X[c] - X[a]);
	const	dist2	= (a: number, x: number, y: number) => (X[a] - x) ** 2 + (Y[a] - y) ** 2;
	const	circumradius2 = (a: number, b: number, c: number) => {
		const	dx = X[b] - X[a], dy = Y[b] - Y[a], ex = X[c] - X[a], ey = Y[c] - Y[a];
		const	bl = dx * dx + dy * dy, cl = ex * ex + ey * ey, d = 0.5 / (dx * ey - dy * ex);
		const	x = (ey * bl - dy * cl) * d, y = (dx * cl - ex * bl) * d;
		return x * x + y * y;
	};

	// the seed: the point nearest the middle, its nearest, and the third that makes the smallest circle with them
	const	midX	= GRID / 2, midY = GRID / 2;
	const	nearest	= (score: (i: number) => number) => {
		let		best = -1, min = Infinity;
		for (let i = 0; i < n; i++) {
			const	s = score(i);
			if (s < min) {
				min		= s;
				best	= i;
			}
		}
		return best;
	};
	const	empty	= {triangles: new Uint32Array(0), halfedges: new Int32Array(0), hull: []};
	if (n < 3)
		return empty;
	const	i0	= nearest(i => dist2(i, midX, midY));
	const	i1	= nearest(i => i === i0 || dist2(i, X[i0], Y[i0]) === 0 ? Infinity : dist2(i, X[i0], Y[i0]));
	let		i2	= nearest(i => i === i0 || i === i1 || cross(i0, i1, i) === 0 ? Infinity : circumradius2(i0, i1, i));
	if (i1 < 0 || i2 < 0)
		return empty;
	let		j1	= i1;
	if (cross(i0, j1, i2) < 0)
		[j1, i2] = [i2, j1];

	const	ax = X[j1] - X[i0], ay = Y[j1] - Y[i0], bx = X[i2] - X[i0], by = Y[i2] - Y[i0];
	const	bl = ax * ax + ay * ay, cl = bx * bx + by * by, d = 0.5 / (ax * by - ay * bx);
	const	cx = X[i0] + (by * bl - ay * cl) * d, cy = Y[i0] + (ax * cl - bx * bl) * d;

	const	ids		= Array.from({length: n}, (_, i) => i).sort((a, b) => dist2(a, cx, cy) - dist2(b, cx, cy));
	const	hashSize	= Math.ceil(Math.sqrt(n));
	const	hullNext	= new Int32Array(n), hullPrev = new Int32Array(n), hullTri = new Int32Array(n), hullHash = new Int32Array(hashSize).fill(-1);
	const	hashKey		= (i: number) => {
		const	dx = X[i] - cx, dy = Y[i] - cy, p = dx / (Math.abs(dx) + Math.abs(dy) || 1);
		return Math.floor((dy > 0 ? 3 - p : 1 + p) / 4 * hashSize) % hashSize;
	};

	const	triangles	= new Uint32Array(Math.max(2 * n - 5, 0) * 3);
	const	halfedges	= new Int32Array(triangles.length);
	let		count		= 0;
	const	link		= (a: number, b: number) => {
		halfedges[a] = b;
		if (b !== -1)
			halfedges[b] = a;
	};
	const	add			= (a: number, b: number, c: number, ha: number, hb: number, hc: number) => {
		const	t = count;
		triangles[t] = a;
		triangles[t + 1] = b;
		triangles[t + 2] = c;
		link(t, ha);
		link(t + 1, hb);
		link(t + 2, hc);
		count += 3;
		return t;
	};

	// inside the circle through a, b, c (anticlockwise)
	const	inCircle	= (a: number, b: number, c: number, p: number) => {
		const	dx = X[a] - X[p], dy = Y[a] - Y[p], ex = X[b] - X[p], ey = Y[b] - Y[p], fx = X[c] - X[p], fy = Y[c] - Y[p];
		const	ap = dx * dx + dy * dy, bp = ex * ex + ey * ey, cp = fx * fx + fy * fy;
		return dx * (ey * cp - bp * fy) - dy * (ex * cp - bp * fx) + ap * (ex * fy - ey * fx) > 0;
	};

	let		hullStart	= i0;
	const	stack: number[] = [];
	// flips the edge a (and those it uncovers) while the point across it is in its triangle's circle; the edge after a, where it ends up
	const	legalize	= (a: number) => {
		let		ar = 0;
		for (;;) {
			const	b	= halfedges[a], a0 = a - a % 3;
			ar	= a0 + (a + 2) % 3;
			if (b === -1 || !inCircle(triangles[ar], triangles[a], triangles[a0 + (a + 1) % 3], triangles[b - b % 3 + (b + 2) % 3])) {
				if (!stack.length)
					break;
				a = stack.pop()!;
				continue;
			}
			const	b0 = b - b % 3, bl = b0 + (b + 2) % 3;
			triangles[a] = triangles[bl];
			triangles[b] = triangles[ar];
			const	hbl = halfedges[bl];
			if (hbl === -1) {
				// the flipped edge was on the hull: its hull entry follows it
				let		e = hullStart;
				do {
					if (hullTri[e] === bl) {
						hullTri[e] = a;
						break;
					}
					e = hullPrev[e];
				} while (e !== hullStart);
			}
			link(a, hbl);
			link(b, halfedges[ar]);
			link(ar, bl);
			stack.push(b0 + (b + 1) % 3);
		}
		return ar;
	};

	hullNext[i0] = hullPrev[i2] = j1;
	hullNext[j1] = hullPrev[i0] = i2;
	hullNext[i2] = hullPrev[j1] = i0;
	hullTri[i0] = 0;
	hullTri[j1] = 1;
	hullTri[i2] = 2;
	for (const i of [i0, j1, i2])
		hullHash[hashKey(i)] = i;
	add(i0, j1, i2, -1, -1, -1);

	const	seen	= new Set<number>([i0, j1, i2].map(i => X[i] * (GRID + 1) + Y[i]));
	for (const i of ids) {
		const	key = X[i] * (GRID + 1) + Y[i];
		if (seen.has(key))
			continue;
		seen.add(key);

		// a hull edge the point sees (it is right of the edge): from near its angle round the hull
		let		start = 0;
		for (let j = 0, k = hashKey(i); j < hashSize; j++) {
			start = hullHash[(k + j) % hashSize];
			if (start !== -1 && start !== hullNext[start])
				break;
		}
		start = hullPrev[start];
		let		e = start, q = hullNext[e];
		while (cross(e, q, i) >= 0) {
			e = q;
			if (e === start) {
				e = -1;
				break;
			}
			q = hullNext[e];
		}
		if (e === -1)
			continue;

		let		t = add(e, i, hullNext[e], -1, -1, hullTri[e]);
		hullTri[i] = legalize(t + 2);
		hullTri[e] = t;

		let		next = hullNext[e];
		for (q = hullNext[next]; cross(next, q, i) < 0; q = hullNext[next]) {
			t = add(next, i, q, hullTri[i], -1, hullTri[next]);
			hullTri[i] = legalize(t + 2);
			hullNext[next] = next;
			next = q;
		}
		if (e === start) {
			for (q = hullPrev[e]; cross(q, e, i) < 0; q = hullPrev[e]) {
				t = add(q, i, e, -1, hullTri[e], hullTri[q]);
				legalize(t + 2);
				hullTri[q] = t;
				hullNext[e] = e;
				e = q;
			}
		}
		hullStart = hullPrev[i] = e;
		hullNext[e] = hullPrev[next] = i;
		hullNext[i] = next;
		hullHash[hashKey(i)] = i;
		hullHash[hashKey(e)] = e;
	}

	const	hull: number[] = [];
	for (let e = hullStart, k = 0; k === 0 || e !== hullStart; e = hullNext[e], k++)
		hull.push(e);
	return {triangles: triangles.slice(0, count), halfedges: halfedges.slice(0, count), hull};
}
