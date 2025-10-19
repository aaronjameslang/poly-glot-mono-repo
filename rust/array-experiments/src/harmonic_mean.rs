pub fn mean(grid: &[f64]) -> f64 {
    let mut total: f64 = 0.0;

    for &value in grid {
        total += 1.0 / value;
    }

    total / grid.len() as f64
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_harmonic_mean_basic() {
        let arr = [1.0, 2.0, 4.0];
        let result = harmonic_mean(&arr);
        // Harmonic mean: 3 / (1/1 + 1/2 + 1/4) = 3 / (1.75) ≈ 1.714
        assert!((result.unwrap() - 1.714).abs() < 0.001);
    }

    #[test]
    fn test_harmonic_mean_1_4_4() {
        let arr = [1.0, 4.0, 4.0];
        let result = harmonic_mean(&arr);
        // Harmonic mean: 3 / (1/1 + 1/4 + 1/4) = 3 / (1.5) = 2.0
        assert!((result.unwrap() - 2.0).abs() < 0.001);
    }

    #[test]
    fn test_harmonic_mean_empty() {
        let arr: [f64; 0] = [];
        assert_eq!(harmonic_mean(&arr), None);
    }

    #[test]
    fn test_harmonic_mean_single() {
        let arr = [5.0];
        assert_eq!(harmonic_mean(&arr), Some(5.0));
    }

    #[test]
    fn test_harmonic_mean_ten_ten() {
        let arr = [10.0, 10.0];
        assert_eq!(harmonic_mean(&arr), Some(5.0));
    }
}
