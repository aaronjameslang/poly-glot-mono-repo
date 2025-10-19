#[allow(unused_variables)]
pub fn get_options<T>(grid: &[impl AsRef<[T]>], x: usize, y: usize) -> Vec<T>
where
    T: Clone + Default + TryFrom<usize> + PartialEq,
    <T as TryFrom<usize>>::Error: std::fmt::Debug,
{
    let len = grid.len();

    // Initialize options with numbers from 1 to len
    let mut options: Vec<T> = (1..=len)
        .map(|n| T::try_from(n).expect("Failed to convert number to type T"))
        .collect();

    let row = grid[y].as_ref();
    // Filter options to remove values found in this row
    options.retain(|option| !row.contains(option));

    // Create a collection of values from the column at index x
    let col: Vec<&T> = grid
        .iter()
        .filter_map(|r| {
            let r = r.as_ref();
            r[x]
        })
        .collect();

    // Filter options to remove values found in this column
    options.retain(|option| !col.contains(&option));
    options
}

#[cfg(test)]
mod tests {
    use super::get_options;

    #[test]
    fn test_get_options_empty() {
        let grid: Vec<Vec<i32>> = vec![];
        let options = get_options(&grid, 0, 0);
        assert_eq!(options, vec![]);
    }

    #[test]
    fn test_get_options_2x2_no_values() {
        let grid = vec![vec![0i32, 0], vec![0, 0]];
        let options = get_options(&grid, 0, 0);
        assert_eq!(options, vec![1, 2]);
    }

    #[test]
    fn test_get_options_2x2_with_values() {
        let grid = vec![vec![1i32, 0], vec![0, 2]];
        let options = get_options(&grid, 0, 0);
        // Should remove the 1 from row 0
        assert_eq!(options, vec![2]);
    }

    #[test]
    fn test_get_options_3x3_with_values() {
        let grid = vec![vec![1i32, 2, 0], vec![0, 0, 0], vec![0, 0, 0]];
        // When checking row 0, should remove 1 and 2
        let options = get_options(&grid, 0, 0);
        assert_eq!(options, vec![3]);

        // When checking row 1, should keep all options since row 1 has all zeros
        let options = get_options(&grid, 0, 1);
        assert_eq!(options, vec![1, 2, 3]);
    }
}
