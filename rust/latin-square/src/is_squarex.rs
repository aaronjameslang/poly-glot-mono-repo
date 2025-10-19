pub fn is_square<T>(grid: &[&[T]]) -> bool {
  let l: usize = grid.len();
  let predicate:  ( Fn(&[T]) -> bool)  = has_length(l);
  let  itr: std::slice::Iter<'_, &[T]> = grid.iter();
  let b = itr.all(predicate)
  b
}

fn has_length<T>(l: usize) -> ( impl Fn(&[T]) -> bool)  {
   move |a: &[T]|  a.len() == l
}

#[cfg(test)]
mod tests {
    use super::is_square;

    // Square Vector tests
    #[test]
    fn test_empty_vec() {
        let grid: Vec<Vec<i32>> = vec![];
        assert!(is_square(&grid));
    }

    #[test]
    fn test_square_vec_2x2() {
        let grid = vec![vec![2, 2], vec![2, 2]];
        assert!(is_square(&grid), "Grid should be square");
    }

    #[test]
    fn test_square_vec_3x3() {
        let grid = vec![vec![3, 3, 3], vec![3, 3, 3], vec![3, 3, 3]];
        assert!(is_square(&grid), "Grid should be square");
    }

    // Non-square Vector tests
    #[test]
    fn test_non_square_vec_1x2() {
        let grid = vec![vec![1, 2]];
        assert!(!is_square(&grid), "Grid should not be square");
    }

    #[test]
    fn test_non_square_vec_2x3_2() {
        let grid = vec![vec![1, 2, 3], vec![4, 5]];
        assert!(!is_square(&grid), "Grid should not be square");
    }

    #[test]
    fn test_non_square_vec_3rows_diff_lengths() {
        let grid = vec![vec![1], vec![2], vec![3, 4]];
        assert!(!is_square(&grid), "Grid should not be square");
    }

    // Square Array tests
    #[test]
    fn test_square_array_2x2() {
        let grid = [[1, 2], [3, 4]];
        assert!(is_square(&grid), "Grid should be square");
    }

    #[test]
    fn test_square_array_3x3() {
        let grid = [[1, 2, 3], [4, 5, 6], [7, 8, 9]];
        assert!(is_square(&grid), "Grid should be square");
    }

    #[test]
    fn test_empty_slice() {
        let empty_slice: &[Vec<i32>] = &[];
        assert!(is_square(empty_slice));
    }

    // Non-square Array tests using individual test functions
    #[test]
    fn test_non_square_array_1() {
        let row1 = [1, 2, 3];
        let row2 = [4, 5];
        let grid = [&row1[..], &row2[..]];
        assert!(!is_square(&grid));
    }

    #[test]
    fn test_non_square_array_2() {
        let row1 = [1];
        let row2 = [2];
        let row3 = [3, 4];
        let grid = [&row1[..], &row2[..], &row3[..]];
        assert!(!is_square(&grid));
    }

    // Mixed type test
    #[test]
    fn test_mixed_types() {
        let row1 = vec![1, 2];
        let row2 = [3, 4];
        let grid = [row1.as_slice(), &row2[..]];
        assert!(is_square(&grid));
    }
}
