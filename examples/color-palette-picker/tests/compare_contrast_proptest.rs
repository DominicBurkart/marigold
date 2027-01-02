use std::cmp::Ordering;

use color_palette_picker::compare_contrast;
use proptest::prelude::*;

type Palette = [[u8; 3]; 3];

const HIGH_CONTRAST: Palette = [[0, 0, 0], [128, 128, 128], [255, 255, 255]];

fn palette() -> impl Strategy<Value = Palette> {
    any::<Palette>()
}

fn reordered_palette() -> impl Strategy<Value = (Palette, Palette)> {
    palette().prop_flat_map(|original| {
        (
            Just(original),
            Just(original.to_vec())
                .prop_shuffle()
                .prop_map(|colors| [colors[0], colors[1], colors[2]]),
        )
    })
}

proptest! {
    #[test]
    fn is_reflexive(a in palette()) {
        prop_assert_eq!(compare_contrast(&a, &a), Ordering::Equal);
    }

    #[test]
    fn is_antisymmetric(a in palette(), b in palette()) {
        prop_assert_eq!(compare_contrast(&a, &b), compare_contrast(&b, &a).reverse());
    }

    #[test]
    fn is_transitive(a in palette(), b in palette(), c in palette()) {
        let mut sorted = [a, b, c];
        sorted.sort_by(compare_contrast);
        let [low, mid, high] = sorted;
        prop_assert_ne!(compare_contrast(&low, &mid), Ordering::Greater);
        prop_assert_ne!(compare_contrast(&mid, &high), Ordering::Greater);
        prop_assert_ne!(compare_contrast(&low, &high), Ordering::Greater);
    }

    #[test]
    fn ignores_the_order_of_colors(
        (original, reordered) in reordered_palette(),
        other in palette(),
    ) {
        prop_assert_eq!(compare_contrast(&original, &reordered), Ordering::Equal);
        prop_assert_eq!(
            compare_contrast(&original, &other),
            compare_contrast(&reordered, &other)
        );
    }

    #[test]
    fn a_repeated_color_ranks_below_black_grey_white(
        color in any::<[u8; 3]>(),
        other in any::<[u8; 3]>(),
    ) {
        let repeated = [color, other, color];
        prop_assert_eq!(compare_contrast(&repeated, &HIGH_CONTRAST), Ordering::Less);
    }
}
