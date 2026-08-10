/// Typed abortive failure.
module Effect.Raise;

/// Raising abandons the current continuation. Recovery is expressed by
/// installing a handler around the computation, never by passing an already
/// evaluated strict argument to a catch operation.
effect Raise(error:Type) requires Resumption(Abort) = {
    function raise[result:Type](problem:error) : result
};

/// Materialize success or failure as ordinary data.
handler AsEither : Raise(error) = {
    return(item) = Right(item);
    function raise[result:Type](problem:error) = Left(problem)
};
