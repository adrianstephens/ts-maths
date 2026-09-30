import { scalar, hasop, canop } from './core.js';
import { Polynomial, PolynomialN, polyNType, coeffOps, sparseClean, integerPolynomial, squareFreeRationalRoots, WithMultiplicity, Factor, squareFreeFactorization } from './polynomial.js';
import { Matrix, makeVec, makeMat,
	bareissOps, bareissType, permute, invpermute, LUDecomposeBareiss, LUDecomposeBareissN, LUSolveBareissN, LUSolveBareissTranspose,
	computeMinimalPolynomial, copyFillHolesVec, similarityTransform0, fillHoles } from './linear.js';
import real from './real.js';
import rational, { canMakeRationalOps } from './rational.js';
import gen, { Mod, ModFactory } from './gen.js';


export class Extension<T> {
	constructor(public alpha: Polynomial<Polynomial<T>>, public poly: Polynomial<T>) {}
	toString() {
		return `alpha: ${this.alpha}, poly: ${this.poly}`;
	}
}

export type MaybeExtension<T>	= Extension<T> | Polynomial<Polynomial<T>>;
export type FactorExt<T> 		= WithMultiplicity<MaybeExtension<T>>;

export type PolyMod<T>			= Mod<Polynomial<T>> & { shift(n: number): PolyMod<T>; };
export type PolyModFactory<T>	= (new (v: Polynomial<T>) => PolyMod<T>) & { wrap(p: Polynomial<T>): PolyMod<T> };

export function PolyModFactory<T extends factorType>(r: Polynomial<T>): PolyModFactory<T> {
	const zero	= gen.zero(r.leadCoeff());
	const one	= gen.from(zero, 1);
	const d		= r.degree();

	class M extends ModFactory(r) {
		shift(n: number) { return this.fix(this.v.shift(n)); }
		/*recip() {
			const A		= Array.from({length: d}, (_, j) => copyFillHolesVec(this.shift(j).v.c, d, zero));
			const Amat	= Matrix(A);
			const {rank, perm} = LUDecomposeBareiss(A);
			const sol	= LUSolveBareissTranspose(A, Array.from({ length: d }, (_, i) => i === 0 ? one : zero), rank);
			if (!sol)
				throw new Error("singular matrix");
			return this.fixed(this.v.create(invpermute(sol, perm)));
		}*/
	}
	return M as any;
}

export type factorOps<T>		= coeffOps<T> & hasop<'sign'|'from'>;
export type factorType			= number | factorOps<any>;

//-----------------------------------------------------------------------------
//	factorOverQ
//-----------------------------------------------------------------------------

export function factorOverQ<T extends factorType & canop<'divmod'>>(f: Polynomial<T>|PolynomialN<T>) {
	return squareFreeFactorization(f).map(({factor, multiplicity}) => {
		const factors: Factor<number>[] = [];
		const ipoly = integerPolynomial(factor);
		const roots = squareFreeRationalRoots(ipoly);

		for (const r of roots)
			factors.push({factor: Polynomial([-Number(r.num), Number(r.den)]), multiplicity});

		if (ipoly.degree() > 0)
			factors.push({factor: ipoly.map(c => Number(c)), multiplicity});

		return factors;
	}).flat();
}

//-----------------------------------------------------------------------------
//	Factorization over extension field K
//-----------------------------------------------------------------------------

export function matrixMinimalPolynomial<T extends factorType>(M: Matrix<T>): PolynomialN<T> | undefined {
	const zero = gen.from(M.c[0][0], 0);
	const alpha = computeMinimalPolynomial(function*(): Generator<T[]> {
		for (let p = M.from(1).fillHoles(zero); ; p = p.mul(M))
			yield p.c.flat();
	});
	if (alpha)
		return PolynomialN(alpha as any) as PolynomialN<T>;
}

function minimalPolynomial<T extends factorType>(S: Polynomial<T>, X: Polynomial<T>): PolynomialN<T> | undefined {
	const d		= S.degree();
	const XmodS	= PolyModFactory(S).wrap(X);
	const zero	= gen.zero(S.leadCoeff());
	const alpha = computeMinimalPolynomial(function*(): Generator<T[]> {
		yield [gen.from(S.leadCoeff(), 1)];
		for (let i = 0, p = XmodS; i < d; i++, p = p.mul(XmodS))
			yield copyFillHolesVec(p.v.c, p.v.c.length, zero);//.slice();
	});

	if (alpha)
		return PolynomialN(alpha.map(a => gen.neg(a) as any));
}

// Factor a square-free polynomial S over K into irreducible factors over K
function splitSquareFreeOverK<T extends factorType>(S: Polynomial<T>, coeffsToTry: T[] = []): Polynomial<T> | undefined {

	const s = S.degree();
	if (s <= 1)
		return;

	const one = gen.from(S.leadCoeff(), 1);

	// compute minimal polynomial of multiplication operator (deterministic)
	const lcm = minimalPolynomial(S, Polynomial(makeVec(s, one)));
	if (!lcm)
		return;

	// gcd between S and lcm may reveal a nontrivial factor
	const g = gen.gcd(S, lcm.unmonic());
	if (g.degree() > 0 && g.degree() < S.degree())
		return g;

	// If operator minimal polynomial did not split S, try per-basis minimal polynomials (annihilators of basis elements)
	// These can reveal nontrivial factors that the operator polynomial misses
	for (let i = 0; i < s; i++) {
		const m = minimalPolynomial(S, Polynomial([one]).shift(i));
		if (m) {
			const g = gen.gcd(S, m.unmonic());
			if (g.degree() > 0 && g.degree() < S.degree())
				return g;
		}
	}

	// Try small deterministic linear combinations of basis elements as multiplication elements in A = K[x]/(S)

	// generate combinations with 1 non-zero coefficients
	for (let i = 0; i < s; i++) {
		for (const a of coeffsToTry) {
			const m = minimalPolynomial(S, Polynomial([a]).shift(i));
			if (m) {
				const g = gen.gcd(S, m.unmonic());
				if (g.degree() > 0 && g.degree() < S.degree())
					return g;
			}
		}
	}

	// generate combinations 2 non-zero coefficients
	for (let i = 0; i < s; i++) {
		for (let j = i + 1; j < s; j++) {
			for (const a of coeffsToTry) {
				for (const b of coeffsToTry) {
					const vec: T[] = [];
					vec[i] = a;
					vec[j] = b;
					const m = minimalPolynomial(S, Polynomial(vec));
					if (m) {
						const g = gen.gcd(S, m.unmonic());
						if (g.degree() > 0 && g.degree() < S.degree())
							return g;
					}
				}
			}
		}
	}
}

export function factorOverK<T extends factorType>(f: Polynomial<T>, coeffsToTry: T[] = []): Factor<T>[] {
	function recurse(S: Polynomial<T>, coeffsToTry: T[] = []): Polynomial<T>[] {
		const split = splitSquareFreeOverK(S, coeffsToTry);
		return split
			? recurse(split).concat(recurse(S.dup().divmod(split)))
			: [S];
	}

	const res: Factor<T>[] = [];
	for (const i of squareFreeFactorization(f)) {
		const pieces = recurse(i.factor, coeffsToTry);
		for (const p of pieces)
			res.push({ factor: p, multiplicity: i.multiplicity });
	}
	return res;
}

//-----------------------------------------------------------------------------
//	Factor Over K_Q
// maybe Trager/Zassenhaus polynomial factorization algorithm 
//-----------------------------------------------------------------------------

// Compute E_i matrices for multiplication-by-t^i projected into subspace spanned by ns.
// build E_i = T^{-1} * (multiplication-by-t^i) * T for i=0..r-1

function computeEis(R: Polynomial<number>, NS: Matrix<number>, NSinv: Matrix<number>, perm: number[], rank: number): Matrix<number>[] {
	const r		= R.degree();

	return Array.from({length: r}, (_, t) =>
		Matrix(NS.c.map(ns => {
			const B = makeVec(NS.rows, 0);
			for (const i in ns) {
				const bv	= ns[i];
				const row	= Math.floor(+i / r) * r;
				const rem	= Polynomial<number>([1]).shift(+i % r + t);
				rem.divmod(R);

				for (const j in rem.c)
					B[row + +j] = rem.c[j] * bv;
			}
		
			return LUSolveBareissN(NSinv.c, permute(B, perm), rank) ?? makeVec(NS.cols, 0);
		}))
	);
}

export function factorSquareFreeOverK_I(S: Polynomial<Polynomial<number>>, R: Polynomial<number>): MaybeExtension<number>[] {
	let		s	= S.degree();
	const	r	= R.degree();
	if (s <= 1 || r <= 0)
		return [S];

	const ModR	= PolyModFactory(R);
	const SmodR = S.scale(R.leadCoeff()).map(i => ModR.wrap(i));
	s	= SmodR.degree();
	if (s < 0)
		return [S];

	const leadMod	= SmodR.leadCoeff();
	const n			= s * r;
	const Mc		= makeMat(n, n, 0);
	const M			= Matrix(Mc);

	// For each basis element t^i x^j (col = j*r + i) compute x * (t^i x^j)
	for (let j = 0; j < s - 1; j++) {
		const base = j * r;
		for (let i = 0; i < r; i++) {
			const col = Mc[base + i];
			const row = base + r;
			const rem = leadMod.shift(i);
			for (const ti in rem.v.c)
				col[row + +ti] = rem.v.c[ti];
		}
	}

	const ScoeffsMod = SmodR.c.slice(0, -1);
	for (let i = 0; i < r; i++) {
		const col = Mc[(s - 1) * r + i];
		for (const k in ScoeffsMod) {
			const row = +k * r;
			const rem = ScoeffsMod[k].neg().shift(i);
			for (const ti in rem.v.c)
				col[row + +ti] = rem.v.c[ti];
		}
	}

	const char		= PolynomialN(M.characteristic());
	const factors	= factorOverQ(char).map(f => f.factor);//ignore multiplicities

	// Try adjoin-root extraction: for each integer factor p(x) of the characteristic polynomial, adjoin a root ζ of p and attempt to find α ∈ K[ζ] with x - α | S in K[ζ][x].
	for (const factor of factors) {
		const d = factor.degree();

		if (d === 1) {
			const root	= Polynomial([factor.c[0]]);
			const S2	= S.dup();
			if (S2.syntheticDiv(root).degree() < 0)
				return [
					Polynomial([root.neg(), Polynomial([1])]),
					...factorSquareFreeOverK_I(S2, R)
				];

			continue;
		}

		const P		= factor.evaluate(M);
		const NS	= P.nullspace();
		if (NS.cols === 0)
			break;

		// make T^-1
		const NSinv	= NS.dup();
		const { perm: NSperm, rank: NSrank } = LUDecomposeBareissN(NSinv.c);

		// build E_i = T^-1 * (multiplication-by-t^i) * T for i=0..dr-1
		const Ei		= computeEis(R, NS, NSinv, NSperm, NSrank);

		// compute M_sub = T^-1 M T
		const M_sub 	= similarityTransform0(M, NS, NSinv, NSperm, NSrank);

		// build F_{u,i} = M_sub^u * E[i] where F_{u,i} represents ζ^u t^i
		const Fmats	= Array<Matrix<number>>(d * r);
		for (let u = 0, t = M_sub.from(1); u < d; u++, t = t.mul(M_sub)) {
			for (let i = 0; i < r; i++)
				Fmats[u * r + i] = t.mul(Ei[i]);
		}

		// M_sub represents x in the nullspace. We want α = Σ α_{u,i} ζ^u t^i ∈ K[ζ] such that M_sub = Σ α_{u,i} F_{u,i}.
		// This is a linear system. We need d·r equations for d·r unknowns. Use the first d·r entries of M_sub (flattened) to form a square system.
		const m			= NS.cols;
		const nvars 	= d * r;
		const eqRows:	number[][] = [];
		const eqB:		number[] = [];
		
		// Take first nvars matrix entries to form square system
		for (let p = 0; eqB.length < nvars && p < m; p++) {
			for (let q = 0; eqB.length < nvars && q < m; q++) {
				eqRows.push(Array.from({length: nvars}, (_, j) => Fmats[j].c[p][q]));
				eqB.push(M_sub.c[p][q]);
			}
		}

		const {perm, rank}	= LUDecomposeBareissN(eqRows);
		const sol			= LUSolveBareissN(eqRows, permute(eqB, perm), rank);
		if (!sol)
			break;

//		const alpha			= Polynomial(sparseClean(Array.from({length: d}, (_, u) => ModR.wrap(Polynomial(sparseClean(Array.from({length: r}, (_, i) => sol[u * r + i])))))));
		const alpha			= Polynomial(sparseClean(Array.from({length: d}, (_, u) => ModR.wrap(Polynomial(sparseClean(sol.slice(u * r, (u + 1) * r)))))));
		const ModZ			= ModFactory(factor.map(c => ModR.wrap(Polynomial([c]))));
		const quot			= SmodR.map(c => ModZ.wrap(Polynomial([c])));
		const rem			= quot.syntheticDiv(ModZ.wrap(alpha));

		// check remainder zero: need to verify all coefficients are zero
		// Dividing degree-s polynomial by linear factor should yield degree s-1 quotient; if quotient degree is too small, this is a degenerate/trivial factorization
		if (rem.v.degree() < 0 && quot.degree() >= S.degree() - 1) {
			// Check if quotient and alpha both live in K (degree 0 in ζ), or if p(ζ) matches R(t)
			if (R.eq(factor) || (alpha.degree() === 0 && quot.c.every(i => i.v.degree() <= 0))) {
				const λ	= alpha.map(i => i.v).evaluate(Polynomial([0, 1]));

				// Recursively factor the linear factor and its cofactor
				const S1 = Polynomial([λ.neg(), Polynomial([1])]);
				return [
					...factorSquareFreeOverK_I(S1, R),
					...factorSquareFreeOverK_I(S.div(S1), R)
				];
			}
			// Otherwise, this is an extension factor: return as Extension
			return [new Extension(alpha.map(c => c.v), factor)];

		}
	}

	// If no proper factor found, S is irreducible
	return [S];
}

// Public API: factor a polynomial S over K = Q[t]/(R).
export function factorOverK_I(S: Polynomial<Polynomial<number>>, R: Polynomial<number>): FactorExt<number>[] {
	const sfR	= squareFreeFactorization(R);
	const Rrad	= sfR.length === 0 ? R.dup() : sfR.reduce((acc, f) => acc.mul(f.factor), Polynomial<number>([1]));
	const sfS	= squareFreeFactorization(S);
	const result = [];

	for (const {factor, multiplicity} of sfS) {
		const pieces = factorSquareFreeOverK_I(factor, Rrad);
		for (const p of pieces)
			result.push({factor: p, multiplicity});
	}
	return result;
}

function maybeExtensionToRational(f: MaybeExtension<number>, den: number) : MaybeExtension<rational> {
	return 'alpha' in f
		? new Extension(f.alpha.map(c => c.map(c => rational(c, den))), f.poly.map(c => rational(c, den)))
		: f.map(c => c.map(c => rational(c, den)));
}

export function factorSquareFreeOverK_Q(S: Polynomial<Polynomial<rational>>, R: Polynomial<rational>): MaybeExtension<rational>[] {
//	const den = real.lcm(...S.c.map(c => c.c.map(c => c.den)).flat(), ...R.c.map(c => c.den));
	return factorSquareFreeOverK_I(
		S.map(c => integerPolynomial(c)),
		integerPolynomial(R)
	).map(f => maybeExtensionToRational(f, 1));
}

// Public API: factor a polynomial S over K = Q[t]/(R).
// Wrapper over factorOverK_I: converts to integers, factors, then converts back.
export function factorOverK_Q(S: Polynomial<Polynomial<rational>>, R: Polynomial<rational>): FactorExt<rational>[] {
//	const den = real.lcm(...S.c.map(c => c.c.map(c => c.den)).flat(), ...R.c.map(c => c.den));
	if (!S || S.degree() < 0)
		return [];
	return factorOverK_I(
		S.map(c => integerPolynomial(c)),
		integerPolynomial(R)
	).map(f => ({ factor: maybeExtensionToRational(f.factor, 1), multiplicity: f.multiplicity}));
}

//-----------------------------------------------------------------------------
//	Interpolation polynomials
//	(monomial basis) from points (x,y)
//-----------------------------------------------------------------------------

export function interpolate<T extends polyNType>(points: [T, T][], _one?: T): Polynomial<T> {
	if (points.length === 0)
		return Polynomial<T>([]);

	if (typeof points[0][0] === 'number')
		return forN(points as [number, number][]) as any;
	
	return forT(points as [any, any][]);

	function forN(points: [number, number][]): Polynomial<number> {
		const res = Polynomial<number>([0]);
		for (const i of points) {
			// basis polynomial Li with value 1 at xi and 0 at others
			let L		= Polynomial<number>([1]);
			let denom	= 1;
			for (const j of points) {
				if (j === i)
					break;
				if (i[0] !== j[0]) {
					L		= L.mul(Polynomial([-j[0], 1]));
					denom	*= i[0] - j[0];
				}
			}
			if (Math.abs(denom) > 1e-18)
				res.selfAdd(L.scale(i[1] / denom));
		}
		return res;
	}

	function forT<T extends coeffOps<T> & hasop<'sign'|'from'>>(points: [T, T][]): Polynomial<T> {
		const one = _one ? _one : points[0][0].from(1);
		const res = Polynomial<T>([one.scale(0)]);
		
		for (const i of points) {
			// basis polynomial Li with value 1 at xi and 0 at others
			let L		= Polynomial([one]);
			let denom	= one;
			for (const j of points) {
				if (j === i)
					break;
				const d = i[0].sub(j[0]);
				if (d.sign()) {
					L		= L.mul(Polynomial([j[0].neg(), one]));
					denom	= denom.mul(d);
				}
			}
			res.selfAdd(L.scale(i[1].div(denom)));
		}
		return res;
	}

}

//-----------------------------------------------------------------------------
//	Resultant and Discriminants
//-----------------------------------------------------------------------------

export function sylvesterMatrix<T>(polys: Polynomial<T>[], zero: T) {
	const size = polys.reduce((a, b) => a + b.degree(), 0);
	const M: T[][] = [];

	if (size > 0 && polys.length > 1) {
		for (const p of polys) {
			const blockRows = size - p.degree();
			for (let r = 0; r < blockRows; r++)
				M.push(p.shift(r).c);
		}
		fillHoles(M, size, zero);
	}
	return M;
}


export function resultant<T extends bareissType & canop<'from'|'neg'>>(p: Polynomial<T>, q: Polynomial<T>): T|undefined {
	const pd = p.degree();
	const qd = q.degree();

	if (pd >= 0 || qd >= 0) {
		const lead = p.leadCoeff();
		if (pd + qd === 0)
			return gen.from(lead, 1);
		const M = sylvesterMatrix([p, q], gen.from(lead, 0));
		const n = M.length;
		const { swaps } = LUDecomposeBareiss(M);
		return gen.negate(M[n - 1][n - 1], !!(swaps & 1));
	}
}

// discriminant = (-1)^{n(n-1)/2} * (1/leadCoeff) * resultant(p, p')
export function discriminant<T extends factorType>(p: Polynomial<T>): T|undefined {
	const	n	= p.degree();
	if (n > 0) {
		const	R	= resultant(p, p.deriv());
		if (R)
			return gen.div(gen.negate(R, !!(((n * (n - 1))) & 2)), p.leadCoeff());
	}
}

//-----------------------------------------------------------------------------
// polynomial factorization via vieta's formulas
//-----------------------------------------------------------------------------

/**
 * Generate Vieta's formulas for a polynomial of given degree
 * Returns equations relating roots to coefficients
 * 
 * For degree n with roots r₁, r₂, ..., rₙ and coefficients c₁, c₂, ..., cₙ:
 * - σ₁ = r₁ + r₂ + ... + rₙ = -c₁
 * - σ₂ = r₁r₂ + r₁r₃ + ... = c₂
 * - σ₃ = r₁r₂r₃ + ... = -c₃
 * - ...
 * - σₙ = r₁r₂...rₙ = (-1)ⁿcₙ
 */
export function vietasFormulas<T extends scalar<T>>(poly: Polynomial<T>, roots: T[]): T[] {
	const n = roots.length;
	if (n !== poly.c.length)
		throw new Error('Number of roots must match number of coefficients');
	
	const equations: T[] = [];
	// Generate elementary symmetric polynomials σₖ
	for (let k = 1; k <= n; k++) {
		const indices = Array.from({ length: k }, (_, i) => i);

		// Build sigma by accumulating products over all k-element subsets of roots
		let sigma = poly.c[0].from(0);
		function generateAndAccumulate(start: number, depth: number) {
			if (depth === k) {
				let product = roots[indices[0]];
				for (let i = 1; i < k; i++)
					product = product.mul(roots[indices[i]]);
				sigma = sigma.add(product);
				return;
			}
			for (let i = start; i <= n - (k - depth); i++) {
				indices[depth] = i;
				generateAndAccumulate(i + 1, depth + 1);
			}
		}

		generateAndAccumulate(0, 0);

		// σₖ = (-1)^{k+1} × c_k (alternating signs)
		const ck = poly.c[k - 1];
		equations.push((k % 2 === 0) ? sigma.sub(ck) : sigma.add(ck));
	}

	return equations;
}

//-----------------------------------------------------------------------------
// Partial fraction decomposition for one-variable rational functions
//	returns an array of terms { root, residue } such that R(x)/Q(x) = sum(residue / (x - root))
//-----------------------------------------------------------------------------

type FactorTerms<T> = {
	factor:		T;
	numerators:	T[];
}

// P is numerator, Q is divisor
export function partialFractionsReal(P: Polynomial<number>, Q: Polynomial<number>) {
	const R			= P.dup();
	P				= R.divmod(Q);

	const terms: FactorTerms<number>[] = [];
	const roots		= Q.realRoots();
	const Qd		= Q.deriv();
	for (const r of roots) {
		const rd = Qd.evaluate(r);
		if (Math.abs(rd) < 1e-12)
			break;
		terms.push({ factor: r, numerators: [ R.evaluate(r) / rd ] });
	}
	return {polyPart: P, terms };
}

// P is numerator, Q is divisor
export function partialFractions<T extends factorType>(P: Polynomial<T>, Q: Polynomial<T>) {
	const R			= P.dup();
	P				= R.divmod(Q);

	const factors	= Q.is(real.is) ? factorOverQ(Q) as Factor<T>[] : squareFreeFactorization(Q);

	// Build the system: each unknown is a coefficient of x^t in the numerator for f_i^k
	const A: T[][] = [];

	for (const {factor, multiplicity} of factors) {
		const d = factor.degree();
		let comp	= Q;//.div(gen.ipow(factor, order)); // Q(x)/f_i(x)^order
		for (let order = 1; order <= multiplicity; order++) {
			comp = comp.div(factor); // Q(x)/f_i(x)^order
			for (let t = 0; t < d; t++)
				A.push(comp.shift(t).c);
		}
	}


	// solve A * x = R
	const zero		= gen.zero(Q.c[0]);
	fillHoles(A, A.length, zero);

//	const Amat = Matrix(A);

	const { rank, perm } = LUDecomposeBareiss(A);
	let sol = LUSolveBareissTranspose(A, copyFillHolesVec(R.c, Q.degree(), zero), rank);

	const terms: FactorTerms<Polynomial<T>>[] = [];

	if (sol) {
		sol = permute(sol, perm);

		// map back to polynomial numerators, using original non-monic factors
		let offset = 0;
		for (const {factor, multiplicity} of factors) {
			const d = factor.degree();
			terms.push({ factor, numerators: Array.from({length: multiplicity}, (_, i) => Polynomial(sol.slice(offset + i * d, offset + (i + 1) * d))) });
			offset += d * multiplicity;
		}
	}
	return {polyPart: P, terms};
}


//-----------------------------------------------------------------------------
//	eigenvalues - exact eigensolver using characteristic polynomial factorization
//	returns eigenspaces with their minimal polynomials and exact rational eigenvectors
//	for an eigenvalue λ that is a root of factor f(x), all eigenvectors span the nullspace of f(M)
//-----------------------------------------------------------------------------

export function eigenVectorForPolynomial<T extends bareissOps<T> & hasop<'from'>>(A: T[][], eigenvalue: Polynomial<T>) {
	return eigenvalue.evaluate(Matrix(A)).nullspace();
}

export function eigenvaluesExact(A: number[][]): Factor<number>[] {
	if (A.length === 0)
		return [];

	const charPoly	= Matrix(A).characteristic();
	const den		= Number(real.commonDenominator(charPoly));
	return factorOverQ(Polynomial([...charPoly.map(ak => ak * den), den]));
}


export function eigenvaluesExactT<T extends canMakeRationalOps<T> & hasop<'sign'>>(A: T[][]): Factor<number>[] {
	if (A.length === 0)
		return [];
	
	const charPoly	= Matrix(A).characteristic();
	const den		= Number(gen.commonDenominator(charPoly));
	const denT		= A[0][0].from(den);
	return factorOverQ(Polynomial([...charPoly.map(ak => +ak.mul(denT)), den]));
}
