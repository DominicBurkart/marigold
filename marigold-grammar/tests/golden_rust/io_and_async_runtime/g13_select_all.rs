async {
    use ::marigold::marigold_impl::*;
    let returning_stream_0 = Box::pin({use ::marigold::marigold_impl::*; ::marigold::marigold_impl::futures::prelude::stream::select_all::select_all([::marigold::marigold_impl::run_stream::run_stream(::marigold::marigold_impl::futures::stream::iter(0..3)),
::marigold::marigold_impl::run_stream::run_stream(::marigold::marigold_impl::futures::stream::iter(5..8).map(|v| async move {f(v)}).buffered(std::cmp::max(2 * (::marigold::marigold_impl::num_cpus::get() - 1), 2)))]).filter_map(|v| ::marigold::marigold_impl::futures::future::ready(g(v)))});

        /// silly function that uses generics to infer the output type (StreamItem) via generics, so that
        /// we can provide the streams as an array of Pin<Box<dyn Stream<Item=StreamItem>>>.
        #[inline(always)]
        fn typed_stream_vec<StreamItem>(v: Vec<core::pin::Pin<Box<dyn futures::Stream<Item=StreamItem>>>>) -> Vec<core::pin::Pin<Box<dyn futures::Stream<Item=StreamItem>>>> {
         v
        }
        let streams_array = typed_stream_vec(vec![
returning_stream_0,
]
);let mut all_streams = ::marigold::marigold_impl::futures::stream::select_all(streams_array);all_streams
}
