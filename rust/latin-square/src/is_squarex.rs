pub fn is_square(grid: &[Vec<i32>]) -> bool {
    grid.iter().all(|row| row.len() == grid.len())
}

#[cfg(test)]
mod tests {
    use super::is_square;

    #[test]
    fn test_square() {
        #[rustfmt::skip]
        let cases = vec![
            vec![],
            vec![vec![2, 2], vec![2, 2]],
            vec![vec![3, 3, 3], vec![3, 3, 3], vec![3, 3, 3]],
        ];

        for case in cases {
            assert!(is_square(&case));
        }
    }

    #[test]
    fn test_non_square() {
        #[rustfmt::skip]
        let cases = vec![
            vec![vec![1, 2]],
            vec![vec![1, 2, 3], vec![4, 5]],
            vec![vec![1], vec![2], vec![3, 4]],
        ];

        for case in cases {
            assert!(!is_square(&case));
        }
    }
}
