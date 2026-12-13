use marigold_grammar::complexity::Cardinality;
use syn::visit::Visit;

const PREFIX: &str = "const _: _ = ";

#[derive(Default)]
struct Verbatim(bool);

impl<'ast> Visit<'ast> for Verbatim {
    fn visit_expr(&mut self, node: &'ast syn::Expr) {
        self.0 |= matches!(node, syn::Expr::Verbatim(_));
        syn::visit::visit_expr(self, node);
    }

    fn visit_item(&mut self, node: &'ast syn::Item) {
        self.0 |= matches!(node, syn::Item::Verbatim(_));
        syn::visit::visit_item(self, node);
    }

    fn visit_type(&mut self, node: &'ast syn::Type) {
        self.0 |= matches!(node, syn::Type::Verbatim(_));
        syn::visit::visit_type(self, node);
    }

    fn visit_pat(&mut self, node: &'ast syn::Pat) {
        self.0 |= matches!(node, syn::Pat::Verbatim(_));
        syn::visit::visit_pat(self, node);
    }

    fn visit_impl_item(&mut self, node: &'ast syn::ImplItem) {
        self.0 |= matches!(node, syn::ImplItem::Verbatim(_));
        syn::visit::visit_impl_item(self, node);
    }

    fn visit_trait_item(&mut self, node: &'ast syn::TraitItem) {
        self.0 |= matches!(node, syn::TraitItem::Verbatim(_));
        syn::visit::visit_trait_item(self, node);
    }

    fn visit_foreign_item(&mut self, node: &'ast syn::ForeignItem) {
        self.0 |= matches!(node, syn::ForeignItem::Verbatim(_));
        syn::visit::visit_foreign_item(self, node);
    }

    fn visit_type_param_bound(&mut self, node: &'ast syn::TypeParamBound) {
        self.0 |= matches!(node, syn::TypeParamBound::Verbatim(_));
        syn::visit::visit_type_param_bound(self, node);
    }
}

pub(crate) fn pretty(code: &str) -> Option<String> {
    let file = syn::parse_str::<syn::File>(&format!("{PREFIX}{code};")).ok()?;
    let mut verbatim = Verbatim::default();
    verbatim.visit_file(&file);
    if verbatim.0 {
        return Some(code.to_string());
    }
    let printed = prettyplease::unparse(&file);
    let body = printed
        .strip_prefix(PREFIX)
        .and_then(|rest| rest.trim_end().strip_suffix(';'));
    Some(body.map_or_else(|| code.to_string(), |body| format!("{body}\n")))
}

pub(crate) fn parses_as_statements(code: &str) -> bool {
    syn::parse_str::<syn::Block>(&format!("{{{code}}}")).is_ok()
}

const MAX_PLAIN_DIGITS: usize = 15;
const MAX_EXACTLY_FORMATTED_BITS: u64 = 4096;

fn scientific(tenths: u64, exponent: usize) -> String {
    let (tenths, exponent) = if tenths >= 100 {
        (10, exponent + 1)
    } else {
        (tenths, exponent)
    };
    format!("~{}.{}e{exponent}", tenths / 10, tenths % 10)
}

pub(crate) fn cardinality(cardinality: &Cardinality) -> String {
    let Cardinality::Exact(n) = cardinality else {
        return cardinality.to_string();
    };
    if n.bits() > MAX_EXACTLY_FORMATTED_BITS {
        let words = n.iter_u64_digits();
        let lower_words = words.len() - 2;
        let top = words
            .rev()
            .take(2)
            .fold(0.0, |top, word| top * 2f64.powi(64) + word as f64);
        let log = top.log10() + (lower_words * 64) as f64 * 2f64.log10();
        let tenths = (10f64.powf(log.fract()) * 10.0).round();
        return scientific(tenths as u64, log as usize);
    }
    let digits = n.to_string();
    if digits.len() <= MAX_PLAIN_DIGITS {
        return digits;
    }
    let lead: u64 = digits[..3].parse().unwrap_or(0);
    scientific((lead + 5) / 10, digits.len() - 1)
}
