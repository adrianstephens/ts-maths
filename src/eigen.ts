import { hasop } from './core.js';
import complex, { complexT, complexOps, complexFor } from './complex.js';
import { Matrix, QRN, QRT } from './linear.js';

type eigenOps<T> = complexOps<T> & hasop<'abs'|'recip'|'lt'>;

// Shifted QR iteration; overwrites A (columns)
function eigenvaluesN(A: number[][]): complex[] {
	const	tol		= 1e-12;
	const	maxIter	= Math.max(1000, 100 * A.length);
	const	eigs: complex[] = [];

	let		m	= A.length;
	for (let iter = 0; m > 1 && iter < maxIter; iter++) {
		const a = A[m - 2][m - 2];
		const b = A[m - 1][m - 2];
		const c = A[m - 2][m - 1];
		const d = A[m - 1][m - 1];

		// Check deflation by looking at entry (m-1, m-2)
		if (Math.abs(c) <= tol * (Math.abs(a) + Math.abs(d))) {
			eigs.push(complex(d, 0));
			m -= 1;
			continue;
		}

		// Wilkinson shift from bottom 2x2 (extracting using the truncated top-m entries)
		const tr	= a + d;
		const disc	= tr * tr - 4 * (a * d - b * c);
		let mu: number;
		if (disc >= 0) {
			const s = Math.sqrt(disc);
			const mu1 = 0.5 * (tr + s);
			const mu2 = 0.5 * (tr - s);
			mu = Math.abs(mu1 - d) < Math.abs(mu2 - d) ? mu1 : mu2;
		} else {
			mu = tr * 0.5;
		}

		for (let j = 0; j < m; j++)
			A[j][j] -= mu;
		const { Q, R } = QRN(A, m, m);
		const RQ = Matrix(R).mul(Matrix(Q));

		// A_next (top m block) = R * Q + mu * I; write back into fullCols top m entries
		for (let j = 0; j < m; ++j) {
			for (let i = 0; i < m; ++i)
				A[j][i] = RQ.c[j][i] + (i === j ? mu : 0);
		}
	}

	// If not fully converged, extract remaining eigenvalues from trailing blocks
	while (m > 1) {
		const a = A[m - 2][m - 2];
		const b = A[m - 1][m - 2];
		const c = A[m - 2][m - 1];
		const d = A[m - 1][m - 1];

		if (Math.abs(c) <= tol * (Math.abs(a) + Math.abs(d))) {
			eigs.push(complex(d, 0));
			m -= 1;

		} else {
			const tr = a + d;
			const s = complex.sqrt(tr * tr - 4 * (a * d - b * c));
			eigs.push(complex(tr).add(s), complex(tr).sub(s));
			m -= 2;
		}
	}

	if (m === 1)
		eigs.push(complex((A[0])[0], 0));

	// eigenvalues collected bottom-up; reverse to have original order
	return eigs.reverse();
}

// Shifted QR iteration; overwrites A (columns)
function eigenvaluesT<T extends eigenOps<T>>(A: T[][]): complexT<T>[] {
	const 	tol		= 1e-12;
	const	maxIter	= Math.max(1000, 100 * A.length);
	const	eigs: complexT<T>[] = [];

	let		m = A.length;
	for (let iter = 0; m > 1 && iter < maxIter; iter++) {
		const a = A[m - 2][m - 2];
		const b = A[m - 1][m - 2];
		const c = A[m - 2][m - 1];
		const d = A[m - 1][m - 1];

		// Check deflation by looking at subdiagonal entry (row m-1, col m-2) => cols[m-2][m-1]
		if (c.abs().lt(a.abs().add(d.abs()).scale(tol))) {
			eigs.push(complexT(d));
			m -= 1;
			continue;
		}

		// Wilkinson shift from bottom 2x2 (extracting using the truncated top-m entries)
		const tr	= a.add(d);
		const disc	= tr.mul(tr).sub(a.mul(d).sub(b.mul(c)).scale(4));
		let mu;
		if (disc.sign() < 0) {
			mu = tr.scale(0.5);
		} else {
			const s = disc.sqrt();
			const mu1 = tr.add(s).scale(0.5);
			const mu2 = tr.sub(s).scale(0.5);
			mu = mu1.sub(d).abs() < mu2.sub(d).abs() ? mu1 : mu2;
		}

		// QR decompose truncated S
		for (let j = 0; j < m; j++)
			A[j][j] = A[j][j].sub(mu);
		const { Q, R } = QRT(A, m, m);
		const RQ = Matrix(R).mul(Matrix(Q));

		// A_next (top m block) = R * Q + mu * I; write back into fullCols top m entries
		for (let j = 0; j < m; ++j) {
			for (let i = 0; i < m; ++i)
				A[j][i] = i == j ? RQ.c[j][i].add(mu) : RQ.c[j][i];
		}
	}

	// If not fully converged, extract remaining eigenvalues from trailing blocks
	while (m > 1) {
		const a = A[m - 2][m - 2];
		const b = A[m - 1][m - 2];
		const c = A[m - 2][m - 1];
		const d = A[m - 1][m - 1];

		if (c.abs().lt(a.abs().add(d.abs()).scale(tol))) {
			eigs.push(complexT(d));
			m -= 1;

		} else {
			const tr = a.add(d);
			const s = complexT.sqrt(tr.mul(tr).sub(a.mul(d).sub(b.mul(c)).scale(4)));
			eigs.push(complexT(tr).add(s), complexT(tr).sub(s));
			m -= 2;
		}
	}

	if (m === 1)
		eigs.push(complexT((A[0])[0]));

	// eigenvalues collected bottom-up; reverse to have original order
	return eigs.reverse();
}

// A is a dense square matrix given as columns
export function eigenvalues(A: number[][]): complex[];
export function eigenvalues<T extends eigenOps<T>>(A: T[][]): complexFor<T>[];
export function eigenvalues(A: any[][]) {
	const copy = A.map(c => c.slice());
	return typeof A[0][0] === 'number' ? eigenvaluesN(copy) : eigenvaluesT(copy);
}
