#![allow(dead_code)]
trait MarigoldFinish {
    type Item;
    fn items(self) -> ::std::pin::Pin<Box<dyn ::marigold::marigold_impl::futures::Stream<Item = Self::Item>>>;
}

impl MarigoldFinish for () {
    type Item = ();
    fn items(self) -> ::std::pin::Pin<Box<dyn ::marigold::marigold_impl::futures::Stream<Item = ()>>> {
        Box::pin(::marigold::marigold_impl::futures::stream::empty())
    }
}

impl<T: 'static> MarigoldFinish
    for ::marigold::marigold_impl::futures::stream::SelectAll<
        ::std::pin::Pin<Box<dyn ::marigold::marigold_impl::futures::Stream<Item = T>>>,
    >
{
    type Item = T;
    fn items(self) -> ::std::pin::Pin<Box<dyn ::marigold::marigold_impl::futures::Stream<Item = T>>> {
        Box::pin(self)
    }
}

struct MarigoldJson<'a, T>(&'a T);

trait MarigoldJsonArray {
    fn json_line(&self) -> String;
}
impl<'a, T: ::marigold::marigold_impl::serde::Serialize, const N: usize> MarigoldJsonArray for &&MarigoldJson<'a, [T; N]> {
    fn json_line(&self) -> String {
        ::serde_json::to_string(&self.0[..]).expect("could not serialize a returned item as JSON")
    }
}

trait MarigoldJsonNestedArray {
    fn json_line(&self) -> String;
}
impl<'a, T: ::marigold::marigold_impl::serde::Serialize, const M: usize, const N: usize> MarigoldJsonNestedArray for &MarigoldJson<'a, [[T; M]; N]> {
    fn json_line(&self) -> String {
        let rows: Vec<&[T]> = self.0.iter().map(|row| &row[..]).collect();
        ::serde_json::to_string(&rows).expect("could not serialize a returned item as JSON")
    }
}

trait MarigoldJsonSerialize {
    fn json_line(&self) -> String;
}
impl<'a, T: ::marigold::marigold_impl::serde::Serialize> MarigoldJsonSerialize for MarigoldJson<'a, T> {
    fn json_line(&self) -> String {
        ::serde_json::to_string(self.0).expect("could not serialize a returned item as JSON")
    }
}

macro_rules! marigold_print_json {
    ($item:expr) => {
        println!("{}", (&&&MarigoldJson(&$item)).json_line())
    };
}
