test_that('Route initialization works', {
  route <- Route$new()
  rook <- fiery::fake_request('www.example.com')
  req <- reqres::Request$new(rook)
  res <- req$respond()
  res$status <- 105L
  expect_snapshot(route$print())
  expect_true(route$dispatch(req))
  expect_equal(res$status, 105L)
  route <- Route$new(
    get = list(
      '/test' = function(request, response, keys, ...) {
        response$status <- 205L
        FALSE
      }
    )
  )
  rook <- fiery::fake_request('www.example.com/test')
  req <- reqres::Request$new(rook)
  res <- req$respond()
  expect_snapshot(route$print())
  expect_false(route$dispatch(req))
  expect_equal(res$status, 205L)
  rook <- fiery::fake_request('www.example.com/test', 'post')
  req <- reqres::Request$new(rook)
  res <- req$respond()
  expect_true(route$dispatch(req))
})

test_that('handlers can get added and removed', {
  route <- Route$new()
  rook <- fiery::fake_request('www.example.com/test')
  req <- reqres::Request$new(rook)
  res <- req$respond()
  route$add_handler('get', '/test', function(request, response, keys, ...) {
    res$status <- 205L
    FALSE
  })
  expect_snapshot(route$print())
  expect_false(route$dispatch(req))
  expect_equal(res$status, 205L)

  res$status <- 404L
  route$remove_handler('get', '/test')
  expect_snapshot(route$print())
  expect_true(route$dispatch(req))
  expect_equal(res$status, 404L)
})

test_that('dispatch dispatches', {
  route <- Route$new()
  rook <- fiery::fake_request('www.example.com/test')
  req <- reqres::Request$new(rook)
  res <- req$respond()
  route$add_handler('all', '/test', function(request, response, keys, ...) {
    res$status <- 205L
    FALSE
  })
  expect_snapshot(route$dispatch(rook), error = TRUE)
  expect_false(route$dispatch(req))
  expect_equal(res$status, 205L)

  route <- Route$new()
  rook <- fiery::fake_request('www.example.com/test/this/route')
  req <- reqres::Request$new(rook)
  res <- req$respond()
  route$add_handler(
    'get',
    '/test/:what/:test',
    function(request, response, keys, ...) {
      res$set_data('keys', keys)
      FALSE
    }
  )
  expect_false(route$dispatch(req))
  expect_equal(res$get_data('keys'), list(what = 'this', test = 'route'))

  route <- Route$new()
  rook <- fiery::fake_request('www.example.com/test')
  req <- reqres::Request$new(rook)
  res <- req$respond()
  route$add_handler('get', '/test', function(request, response, keys, ...) {
    stop('not working', call. = FALSE)
    TRUE
  })
  expect_snapshot(route$dispatch(req), error = TRUE)

  route <- Route$new(ignore_trailing_slash = TRUE)
  rook <- fiery::fake_request('www.example.com/test')
  req <- reqres::Request$new(rook)
  res <- req$respond()
  route$add_handler('all', '/test', function(request, response, keys, ...) {
    res$status <- 205L
    FALSE
  })
  route$add_handler('all', '/test/:param', function(request, response, keys, ...) {
    res$status <- 205L
    FALSE
  })
  rook <- fiery::fake_request('www.example.com/test/me/')
  req <- reqres::Request$new(rook)
  res <- req$respond()
  route$dispatch(req)

  expect_snapshot(route$dispatch(rook), error = TRUE)
  expect_false(route$dispatch(req))
  expect_equal(res$status, 205L)
})

test_that('route remapping works', {
  # first, test for adding a prefix to a route path
  r <- Route$new()
  original <- function(request, response, keys, ...) {
    response$status <- 200L
    response$body <- "All is good"
    return(FALSE)
  }
  r$add_handler("get", "/", original)
  r$remap_handlers(function(method, path, handler) {
    r$add_handler(method, paste0('/prefix', path), handler)
  })
  expect_identical(
    r$get_handler("get", "/prefix/"),
    original
  )

  # next, test we can modify the route handler
  new_handler <- function(request, response, keys, ...) {
    response$status <- 404L
    response$body <- "Not so good"
    return(FALSE)
  }
  r$remap_handlers(function(method, path, handler) {
    r$add_handler(method, paste0('/prefix2', path), new_handler)
  })
  expect_identical(
    r$get_handler("get", "/prefix2/prefix/"),
    new_handler
  )
})

test_that("keys are case sensitive", {
  r <- Route$new()
  key_handler <- function(keys, ...) {
    print(keys)
    TRUE
  }
  r$add_handler("all", "/:key", key_handler)
  rook <- fiery::fake_request('www.example.com/a_Test')
  req <- reqres::Request$new(rook)
  expect_snapshot(r$dispatch(req))
})

test_that("reject_missing_methods responds with 405 and preserves existing all handler", {
  r <- Route$new()
  r$add_handler(
    "get",
    "/test",
    function(request, response, keys, ...) {
      response$status <- 200L
      FALSE
    },
    reject_missing_methods = TRUE
  )

  req_get <- reqres::Request$new(fiery::fake_request('www.example.com/test', 'get'))
  expect_false(r$dispatch(req_get))
  expect_equal(req_get$respond()$status, 200L)

  req_post <- reqres::Request$new(fiery::fake_request('www.example.com/test', 'post'))
  expect_false(r$dispatch(req_post))
  res_post <- req_post$respond()
  expect_equal(res_post$status, 405L)
  expect_equal(res_post$get_header("Allow"), "GET")

  r$add_handler(
    "post",
    "/test",
    function(request, response, keys, ...) {
      response$status <- 201L
      FALSE
    },
    reject_missing_methods = TRUE
  )

  req_delete <- reqres::Request$new(fiery::fake_request('www.example.com/test', 'delete'))
  expect_false(r$dispatch(req_delete))
  res_delete <- req_delete$respond()
  expect_equal(res_delete$status, 405L)
  expect_equal(res_delete$get_header("Allow"), "GET, POST")

  all_handler <- function(request, response, keys, ...) {
    response$status <- 204L
    FALSE
  }
  r2 <- Route$new()
  r2$add_handler("all", "/existing", all_handler)
  r2$add_handler(
    "get",
    "/existing",
    function(request, response, keys, ...) {
      response$status <- 200L
      FALSE
    },
    reject_missing_methods = TRUE
  )
  expect_identical(r2$get_handler("all", "/existing"), all_handler)

  req_existing_post <- reqres::Request$new(
    fiery::fake_request('www.example.com/existing', 'post')
  )
  expect_false(r2$dispatch(req_existing_post))
  expect_equal(req_existing_post$respond()$status, 204L)

  r3 <- Route$new()
  r3$add_handler(
    "get",
    "noslash",
    function(request, response, keys, ...) {
      response$status <- 200L
      FALSE
    },
    reject_missing_methods = TRUE
  )
  req_noslash <- reqres::Request$new(
    fiery::fake_request('www.example.com/noslash', 'post')
  )
  expect_false(r3$dispatch(req_noslash))
  res_noslash <- req_noslash$respond()
  expect_equal(res_noslash$status, 405L)
  expect_equal(res_noslash$get_header("Allow"), "GET")
})
