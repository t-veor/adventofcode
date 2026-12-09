// Of course I could just import nalgebra, but that's no fun.

pub const EPSILON: f64 = 1e-12;

pub fn gauss_jordan_elimination(mut matrix: Vec<Vec<f64>>) -> Vec<Vec<f64>> {
    let rows = matrix.len();
    let cols = matrix[0].len();

    let mut pivot_row = 0;
    let mut pivot_col = 0;

    while pivot_row < rows && pivot_col < cols {
        let new_pivot_row = (pivot_row..rows)
            .max_by(|&a, &b| {
                matrix[a][pivot_col]
                    .abs()
                    .total_cmp(&matrix[b][pivot_col].abs())
            })
            .unwrap();

        if matrix[new_pivot_row][pivot_col].abs() < EPSILON {
            pivot_col += 1;
        } else {
            matrix.swap(pivot_row, new_pivot_row);
            let pivot = matrix[pivot_row][pivot_col];
            for x in matrix[pivot_row].iter_mut() {
                *x /= pivot;
            }

            for r in 0..rows {
                if r == pivot_row {
                    continue;
                }

                let factor = matrix[r][pivot_col];
                for c in 0..cols {
                    matrix[r][c] -= factor * matrix[pivot_row][c];
                }
            }

            pivot_row += 1;
            pivot_col += 1;
        }
    }

    matrix
}
