check_cave <- memoise::memoise(function(min_version=NULL) {
  check_reticulate()
  tryCatch(
    cv <- reticulate::import("caveclient"),
    error = function(e) {
      plp=reticulate::py_list_packages()
      plpc=plp[plp$package=='caveclient',]
      errmsg <- if(nrow(plpc)==0)
        paste(
          "Please install the python caveclient package:\n",
          "This should normally work:\n",
          "fafbseg::simple_python()\n",
          "For more details see ?simple_python\n\n"
        )
      else
        paste(
          "Python caveclient installed but I'm having trouble loading it:\n",
          "fafbseg::simple_python(pkgs='caveclient') might help\n"
        )
      stop(call. = F, errmsg, as.character(e))
    }
  )
  if(!is.null(min_version)) {
    warning("min_version not yet implemented for caveclient")
  #   cvv=numeric_version(cloudvolume_version())
  #   if(!isTRUE(cvv >= min_version))
  #     stop("You need cloudvolume version: ", min_version, " but you have: ", cvv,
  #          "\n  Please update e.g. using\n",
  #          "fafbseg::simple_python('basic')")
  }
  cv
})



#' Low level access to the Flywire CAVE annotation system
#'
#' @details This depends on installation of the Python caveclient library. See
#'   \code{\link{flywire_cave_query}} for more details.
#'
#'   The (relatively expensive) Python \code{caveclient} object is memoised for
#'   12h per session, but its \emph{materialisation version} is kept current
#'   independently. caveclient pins the version at first use and never refreshes
#'   it, so a long-lived client could otherwise drift onto a version that later
#'   expires server-side, at which point queries silently return no rows.
#'   \code{flywire_cave_client} therefore re-checks the latest version at most
#'   once every 15 minutes and updates the client in place when it advances,
#'   printing a message when it does. Tune the interval with
#'   \code{options(fafbseg.cave.version.ttl = <seconds>)} and the client
#'   lifetime with \code{options(fafbseg.cave.client.ttl = <seconds>)}.
#'
#'   By default the caveclient logger level is set to \code{"WARNING"}, to
#'   suppress routine \code{INFO} that might otherwise be captured by R side
#'   functions. Genuine caveclient \code{WARNING} / \code{ERROR} records still
#'   propagate. Override via \code{options(fafbseg.caveclient.loglevel =
#'   "INFO")} (or any other Python \code{logging} level name).
#'
#' @param datastack_name defaults to the value selected by
#'   \code{\link{choose_segmentation}} and to "flywire_fafb_production" when
#'   that is missing. See \url{https://global.daf-apis.com/info/} for other
#'   options.
#' @return The \code{caveclient.frameworkclient.CAVEclientFull} Python module
#'   wrapped by reticulate.
#' @export
#'
#' @examples
#' \donttest{
#' fac <- flywire_cave_client()
#' fac$annotation$get_tables()
#' fac$annotation$get_table_metadata('nuclei_v1')
#'
#' # annotation tables that have been materialised in order to map XYZ
#' # points onto current root ids (and immutable supervoxel ids)
#' # typically the same as fac$annotation$get_tables()
#' fac$materialize$get_tables()
#'
#' info=fac$info$get_datastack_info()
#' # the default synapse table for the dataset
#' info$synapse_table
#' }
#'
#' \dontrun{
#' # get help on python cave client
#' reticulate::py_help(fac$info$get_datastack_info)
#' }
flywire_cave_client <- memoise::memoise(function(datastack_name = getOption("fafbseg.cave.datastack_name", "flywire_fafb_production")) {
  client=cave_client_build(datastack_name = datastack_name)
  # caveclient pins `_version` to the latest at first access and never refreshes
  # it, so a long-lived (memoised) client can drift onto a version that later
  # expires server-side -> queries then silently return 0 rows. Re-check the
  # latest version at most once per short window (this outer memoise, default
  # 15min) and update the client in place if it advanced. Steady state is one
  # cheap GET (most_recent_version()); the heavy client object is untouched. We
  # read `_version` directly for the comparison to avoid tripping caveclient's
  # lazy getter (which would fire its own most_recent_version() on a fresh
  # client). Wrapped in try() so a transient network blip leaves the working
  # client alone rather than erroring.
  try({
    # coerce to a plain integer whether or not the client auto-converts
    # (a fresh `_version` is Python None -> NULL; once set it is a numpy int)
    as_ver=function(x) {
      if(inherits(x, "python.builtin.object")) x=reticulate::py_to_r(x)
      if(is.null(x) || length(x)==0) NA_integer_ else as.integer(x)
    }
    latest=as_ver(client$materialize$most_recent_version())
    cur=as_ver(reticulate::py_get_attr(client$materialize, "_version"))
    if(!is.na(latest) && !isTRUE(cur==latest)) {
      # set `_version` directly rather than via the public setter: `latest` is
      # already a current (non-expired) version from most_recent_version(), so
      # we skip the setter's redundant (and heavier) get_versions(expired=TRUE)
      # validation call.
      reticulate::py_set_attr(client$materialize, "_version", as.integer(latest))
      if(!is.na(cur))
        message(sprintf("Materialisation version for %s advanced %d -> %d",
                        datastack_name, cur, latest))
    }
  }, silent = TRUE)
  client
}, ~memoise::timeout(getOption("fafbseg.cave.version.ttl", 15*60)))

# Build the (relatively expensive) Python CAVEclient: construction does auth and
# endpoint discovery, so we hold the object for a long window and reuse it across
# many queries. Version freshness is handled by flywire_cave_client(), not here.
# @noRd
cave_client_build <- memoise::memoise(function(datastack_name = getOption("fafbseg.cave.datastack_name", "flywire_fafb_production")) {
  cavec=check_cave()
  client = try(cavec$CAVEclient(datastack_name))
  if(inherits(client, 'try-error')) {
    ui_todo("\nPlease run dr_fafbseg() to help diagnose.")
    stop("There seems to be a problem connecting to datastack: ", datastack_name)
  }
  # Silence routine caveclient INFO chatter (e.g. live_live_query's
  # "pt_supervoxel_id has 0 to update" / "num zero svids: 0" lines) which
  # otherwise leaks out via flywire_cave_query()'s py_capture_output() wrapper.
  # caveclient writes via per-module loggers that propagate to root, so
  # setting the level on the top-level `caveclient` logger silences every
  # caveclient.* child without touching unrelated Python logging. Genuine
  # WARNING / ERROR records still propagate. Honour
  # `fafbseg.caveclient.loglevel` for users who want a different threshold.
  # Done after CAVEclient() construction so that anything caveclient emits
  # during its own initialisation is not suppressed.
  try({
    logging <- reticulate::import("logging", convert = FALSE)
    loglevel <- toupper(getOption("fafbseg.caveclient.loglevel", "WARNING"))
    logging$getLogger("caveclient")$setLevel(logging[[loglevel]])
  }, silent = TRUE)
  client
}, ~memoise::timeout(getOption("fafbseg.cave.client.ttl", 12*3600)))

#' Query the FlyWire CAVE annotation system
#'
#' @details CAVE (Connectome Annotation Versioning Engine) provides a shared
#'   infrastructure for a number of connectomics projects involving Sebastian
#'   Seung's group at Princeton and collaborators at the Allen Institute. There
#'   is both a backend system running on their servers and a Python client for
#'   end users.
#'
#'   You can find out more at \url{https://caveclient.readthedocs.io/} as well
#'   as looking at the Python notebooks on the github repo
#'   \url{https://github.com/seung-lab/CAVEclient}.
#'
#'   The annotation system shares authentication infrastructure with the rest of
#'   the FlyWire API (see \code{\link{flywire_set_token}}).
#'
#' @section CAVE Materialisation Versions and Timestamps: CAVE has a concept of
#'   table snapshots identified by an integer materialization \code{version}
#'   number. In some cases you may wish to query a table at this defined version
#'   number so that you can avoid root_ids changing during an analysis. Your
#'   calls will also be faster since no root id updates are required.
#'
#'   Note however that materialisation versions expire at which point the
#'   corresponding version of the database is expunged. However it is still
#'   possible to find the timestamp for an expired materialisation version.
#'   \code{flywire_cave_query} does this automatically using
#'   \code{\link{flywire_timestamp}}. In these circumstances queries will again
#'   be slower (quite possibly slower than the live query) since all root ids
#'   must be recalculated to match the timestamp.
#'
#'   CAVE's ability to handle different timepoints is key to analysis for a
#'   continually evolving segmentation but is frankly a little difficult for
#'   users to work with. You will find things simplest if you either \itemize{
#'
#'   \item use a long-term support (LTS) version, which will not expire such as
#'   the 630 version for the June 2023 public release or the 783 version to
#'   accompany the published FlyWire papers.
#'
#'   \item use the latest CAVE version
#'
#'   }
#' @section Live and Live Live queries: CAVE versions the segmentation and
#'   annotation tables with shared version numbers. When a dataset is stable,
#'   using this single version works well. However, we have found that this
#'   arrangement is not ideal in many situations, as annotations often evolve
#'   even though the segmentation is static.
#'
#'   CAVE has two options to update annotations to a different point in time:
#'   \enumerate{
#'
#'   \item \bold{Live queries} take the contents of a table at some version and
#'   updates the root ids to match a later timepoint (usually now). However the
#'   set of annotations remains stuck at the selected version. The starting
#'   materialisation version is chosen to be the most recent one preceding the
#'   requested timepoint.
#'
#'   \item \bold{Live live queries} (CAVE terminology, \code{live=2}) can return
#'   the state of an annotation table at an arbitrary timepoint. This includes
#'   annotations that have not yet been incorporated into a released
#'   materialisation version.
#'
#'   }
#'
#'   We have found that these different query modes do not cover all of our use
#'   cases. In particular we often want to be able to travel \emph{backwards} in
#'   time, taking a current annotation table and mapping the root_ids onto an
#'   earlier state of the segmentation. You can access this functionality by
#'   setting the \code{timetravel} argument. Under the hood this uses a live
#'   live query using a now timestamp, followed by translating all root ids back
#'   to their earlier state using the associated supervoxel ids.

#' @section CAVE Views: In addition to regular database tables, CAVE provides
#'   support for \bold{views}. These are based on a SQL query which typically
#'   aggregates or combines multiple tables. For an example an aggregation might
#'   define the total number of output synapses for some selected neurons.
#'
#'   At present there are several restrictions on views. For example, you can
#'   only fetch views using an unexpired materialisation version (and you cannot
#'   specify a timepoint using a timestamp) . Furthermore some \code{filter_in,
#'   filter_out} queries using columns created by the SQL statement may not be
#'   possible.
#'
#' @section CAVE Row Limits: CAVE servers limit the number of rows that can be
#'   returned for any query, typically 500,000 rows. For many queries you can
#'   still use increasing values of \code{offset} to page through the results.
#'   However, there appear to be restrictions to this. In particular for the
#'   synapse table, rows are returned in \emph{random} order. Therefore, even if
#'   you set your own row \code{limit} lower than the server's, you still cannot
#'   fetch all the rows of your query. Other tables (e.g. nuclei) do not have
#'   this limitation.
#'
#' @param table The name of the table (or view, see views section) to query
#' @param select_columns Either a character vector naming columns or a python
#'   dict (required if the query involves multiple tables).
#' @param live Whether to use live query mode, which updates any root ids to
#'   their current value (or to another \code{timestamp} when provided). Values
#'   of \code{TRUE} or \code{1} select CAVE's \emph{Live} mode, while \code{2}
#'   selects \code{Live live} mode which gives access even to annotations that
#'   are not part of a materialisation version. See section \bold{Live and Live
#'   Live queries} for details.
#' @param version An optional CAVE materialisation version number. See details
#'   and examples.
#' @param timestamp An optional timestamp as a string or POSIXct, interpreted as
#'   UTC when no timezone is specified.
#' @param timetravel Whether to interpret \code{version}/\code{timestamp} as a
#'   defined point in the past to which the very \emph{latest} annotations will
#'   be sent back in time, recalculating root ids as necessary.
#' @param filter_in_dict,filter_out_dict,filter_regex_dict Optional arguments
#'   consisting of key value lists that restrict the returned rows (keeping only
#'   matches or filtering out matches). Commonly used to selected rows for
#'   specific neurons. See examples and CAVE documentation for details.
#' @param limit whether to limit the number of rows per query (\code{NULL}
#'   implies no client side limit but there is typically a server side limit of
#'   500,000 rows).
#' @param offset a 0-indexed row number, allows you to page through long results
#'   (but see section \bold{CAVE Row Limits} for some caveats)
#' @param fetch_all_rows Whether to fetch all rows of a query that exceeds limit
#'   (default \code{FALSE}). See section \bold{CAVE Row Limits} for some
#'   caveats.
#' @param ... Additional arguments to the query method. See examples and
#'   details.
#' @inheritParams flywire_cave_client
#'
#' @return A \code{tibble}. Note that xyzmatrix can be used on single columns
#'   containing XYZ locations.
#' @export
#' @seealso \code{\link{flywire_cave_client}}
#' @family cave-queries
#' @examples
#' \donttest{
#' # note use of limit to restrict the number of rows (must be integer)
#' n10=flywire_cave_query(table = 'nuclei_v1', limit=10L)
#' head(as.data.frame(n10))
#' }
#' \dontrun{
#' nuclei_v1=flywire_cave_query(table = 'nuclei_v1')
#' points3d(xyzmatrix(nuclei_v1$pt_position))
#'
#' library(elmr)
#' # calculate signed distance to FAFB surface
#' # NB this surface is not a perfect fit in the optic lobes
#' nuclei_v1$d=pointsinside(xyzmatrix(nuclei_v1$pt_position), FAFB.surf,
#'   rval = 'dist')
#' points3d(xyzmatrix(nuclei_v1$pt_position),
#'   col=matlab::jet.colors(20)[cut(nuclei_v1$d,20)])
#' plot3d(FAFB)
#' }
#' # Example of a query on a table
#' \dontrun{
#' # the Princeton (mostly) and Cambridge groups have tagged some bodies as
#' # not a neuron - these are often glia.
#' nans=flywire_cave_query('neuron_information_v2',
#'   filter_in_dict = list(tag='not a neuron'))
#' nrow(nans)
#' table(nans$user_id)
#' }
#' \dontrun{
#' psp_351=flywire_cave_query(table = 'proofreading_status_public_v1',
#'   version=351)
#' # get the last listed materialisation version
#' fcc=flywire_cave_client()
#' lastv=tail(fcc$materialize$get_versions(), n=1)
#' # pull that
#' psp_last=flywire_cave_query(table = 'proofreading_status_public_v1',
#'   version=lastv)
#' }
#'
#' \dontrun{
#' # timetravel query example
#' # note use of allow_missing_lookups=T as not infrequently materialisation
#' # can fail for a neuron
#' cambridge_celltypes_v2.783 <- flywire_cave_query('cambridge_celltypes_v2', version = 783,
#'   timetravel=TRUE, allow_missing_lookups=TRUE,
#'   select_columns = list(cambridge_celltypes_v2=c("id", "tag", "pt_root_id", "pt_supervoxel_id")))
#'
#' # querying by regex on a cell type in this table
#' mbon012<- flywire_cave_query('cambridge_celltypes_v2', version = 783,
#' timetravel=TRUE, allow_missing_lookups=TRUE, filter_regex_dict = c(tag='MBON0[12]'))
#' }
flywire_cave_query <- function(table,
                               datastack_name = getOption("fafbseg.cave.datastack_name", "flywire_fafb_production"),
                               version=NULL,
                               timestamp=NULL,
                               live=is.null(version),
                               timetravel=FALSE,
                               filter_in_dict=NULL,
                               filter_out_dict=NULL,
                               filter_regex_dict=NULL,
                               select_columns=NULL,
                               offset=0L,
                               limit=NULL,
                               fetch_all_rows=FALSE,
                               ...) {
  if(isTRUE(live) && !is.null(version))
    warning("live=TRUE so ignoring materialization version")
  if(is.null(live) && !is.null(timestamp))
    live=TRUE
  if(isFALSE(live) && is.null(version)) {
    warning("Defaulting to latest materialisation version since live=FALSE\n",
            "Specify `version='latest' instead to avoid this warning")
    version=flywire_version('latest', datastack_name = datastack_name)
  }

  if(!is.null(timestamp) && !is.null(version))
    stop("You can only supply one of timestamp and materialization version")

  check_package_available('arrow')
  fac=flywire_cave_client(datastack_name=datastack_name)
  offset=checkmate::asInt(offset, lower = 0L)
  if(!is.null(limit)) limit=checkmate::asInt(limit, lower = 0L)
  is_view=table %in% cave_views(fac)
  version=flywire_version(version, datastack_name = datastack_name)
  if(!is.null(version)) {
    available=version %in% flywire_version('available', datastack_name = datastack_name)
    if(!available) {
      if(is_view)
        stop("Sorry! Views only work with unexpired materialisation versions.\n",
             "See https://flywire-forum.slack.com/archives/C01M4LP2Y2D/p1697956174773839 for info.")
      timestamp=flywire_timestamp(version, datastack_name = datastack_name, convert = F)
      message("Materialisation version no longer available. Falling back to (slower) timestamp!")
      # we need to use live query to fetch a timestamp when the version has
      # expired
      if(isFALSE(live)) live=TRUE
      version=NULL
    }
  }

  # store current time just once in case we iterate over multiple offsets
  now=flywire_timestamp(timestamp = 'now', convert = FALSE)
  if(timetravel) {
    # we will first use the latest time and then travel to timestamp2
    timestamp2=flywire_timestamp(version, timestamp = timestamp, datastack_name = datastack_name)
    timestamp=now
    version=NULL
    live=2L
  }
  # A live live query at exactly a version's timestamp is now rejected (HTTP
  # 400) once the table has changed since that version (MaterializationEngine
  # 0df3885), so ask for 1 ms after the version instead.
  if(isTRUE(live==2) && !is.null(version)) {
    timestamp=flywire_timestamp(version, datastack_name = datastack_name) + 0.001
    version=NULL
  }

  filter_in_dict=cavedict_rtopy(filter_in_dict,
                                wrap_table = if(isTRUE(live==2)) table else NULL)
  filter_out_dict=cavedict_rtopy(filter_out_dict)
  # filter_regex_dict=cavedict_rtopy(filter_regex_dict,
                                   # wrap_table = if(live==2) table else NULL, list_elements = F)

  if(!is.null(filter_regex_dict)) {
    was_char=is.character(filter_regex_dict)
    if(was_char) {
      filter_regex_dict=as.list(filter_regex_dict)
      if(isTRUE(live==2)) {
        warning("When live==2 / timetravel=T filter_regex_dict should be a list of form: ",
                "`list(<table_name>=c(<colname>='<regex>'))`","\n",
                "I'm going to try and format your input correctly.")
        filter_regex_dict=list(filter_regex_dict)
        names(filter_regex_dict)=table
      }
    }
  }

  if(!is.null(select_columns)) {
    if(isTRUE(live==2) && is.character(select_columns)) {
      warning("When live==2 / timetravel=T select_columns should be a list of form: ",
              "`list(<table_name>=c('col1', 'col2'))`","\n",
              "I'm going to try and format your input correctly.")
      select_columns=list(select_columns)
      names(select_columns)=table
    }
  }

  annotdfs=list()
  while(offset>=0) {
    pymsg <- reticulate::py_capture_output({
      annotdf <- if(is_view) {
        if(!is.null(timestamp))
          stop("Sorry! You cannot specify a timestamp when querying a view.\n",
                  "You can specify older timepoints by using unexpired materialisation versions.\n",
                  "See https://flywire-forum.slack.com/archives/C01M4LP2Y2D/p1697956174773839 for info.")
        reticulate::py_call(fac$materialize$query_view, view_name=table,
                            materialization_version=version,
                            filter_in_dict=filter_in_dict,
                            filter_out_dict=filter_out_dict,
                            filter_regex_dict=filter_regex_dict,
                            select_columns=select_columns,
                            offset=offset, limit=limit, ...)
        } else if(isTRUE(live==2)) {
          # Live query updates ids
          timestamp <- if(is.null(timestamp) && is.null(version)) now
          else flywire_timestamp(timestamp = timestamp, version=version, convert = FALSE)
          reticulate::py_call(fac$materialize$live_live_query, table=table,
                              timestamp=timestamp, filter_in_dict=filter_in_dict,
                              filter_out_dict=filter_out_dict,
                              filter_regex_dict=filter_regex_dict,
                              select_columns=select_columns,
                              offset=offset, limit=limit, ...)
        } else if(isTRUE(live)) {
          # Live query updates ids
          timestamp <- if(is.null(timestamp)) now
          else flywire_timestamp(timestamp = timestamp, convert = FALSE)
          reticulate::py_call(fac$materialize$live_query, table=table,
                              timestamp=timestamp, filter_in_dict=filter_in_dict,
                              filter_out_dict=filter_out_dict,
                              filter_regex_dict=filter_regex_dict,
                              select_columns=select_columns,
                              offset=offset, limit=limit, ...)
        } else {
          if(!is.null(timestamp))
            warning("ignoring timestamp when `live=FALSE`")
          reticulate::py_call(fac$materialize$query_table, table=table,
                              materialization_version=version,
                              filter_in_dict=filter_in_dict,
                              filter_out_dict=filter_out_dict,
                              filter_regex_dict=filter_regex_dict,
                              select_columns=select_columns,
                              offset=offset, limit=limit, ...)
        }
        annotdf <- pandas2df(annotdf, tibble = TRUE)
      }
    )
    annotdfs[[length(annotdfs)+1]]=annotdf
    limited_query=isTRUE(grepl("Limited query to", pymsg))
    if(limited_query && is.null(limit) && !fetch_all_rows)
      warning(paste(pymsg,"\nUse fetch_all_rows=T or set an explicit limit to avoid warning!"))
    else if(!limited_query && nzchar(pymsg)) {
      warning(pymsg)
    }
    offset <- if(fetch_all_rows && limited_query)
      offset+nrow(annotdf)
    else -1L
    # message("offset:", offset)
  }
  res <- if(length(annotdfs)==1) annotdfs[[1]]
  else
    bind_pages(annotdfs)
  if(timetravel) {
    if(!all(c('pt_supervoxel_id', 'pt_root_id') %in% colnames(res)))
      stop("Sorry I do not know how to time travel dataframes without `pt_supervoxel_id`, `pt_root_id` columns!",
           if(is.null(select_columns)) '' else
             '\nPlease review your value of `select_columns`!')
    res$pt_root_id=flywire_updateids(
      res$pt_root_id, svids = res$pt_supervoxel_id, timestamp = timestamp2,
      cache = T, Verbose = F)
  }
  res
}


# Join pages of results. The type of an id column depends on the size of the ids
# in that page, and dplyr refuses to combine double with integer64.
bind_pages <- function(pages) {
  i64cols <- unique(unlist(lapply(pages, function(df)
    names(df)[vapply(df, bit64::is.integer64, logical(1))])))
  pages <- lapply(pages, function(df) {
    for(col in intersect(i64cols, names(df))) {
      # leave anything that isn't an exact id for bind_rows() to complain about
      if(is.numeric(df[[col]]))
        df[[col]] <- tryCatch(nat.utils::id2int64(df[[col]]),
                              warning=function(w) df[[col]])
    }
    df
  })
  dplyr::bind_rows(pages)
}

cave_views <- memoise::memoise(function(fac=flywire_cave_client()) {
  vv=fac$materialize$get_views()
  names(vv)
})

cavedict_rtopy <- function(dict, wrap_table=NULL) {
  if(is.null(dict) || inherits(dict, 'python.builtin.dict'))
    return(dict)
  # CAVE wants each entry to be a list and ids to be ints
  for (i in seq_along(dict)) {
    if (all(is.integer64(dict[[i]])) || all(valid_id(dict[[i]])))
      dict[[i]]=rids2pyint(unlist(dict[[i]]))
    else if (!is.list(dict[[i]]))
      dict[[i]]=as.list(dict[[i]])
  }
  checkmate::check_names(names(dict), type = 'unique')
  if(!is.null(wrap_table) && ! wrap_table %in% names(dict)) {
    dict=list(dict)
    names(dict)=wrap_table
  }
  pydict=reticulate::r_to_py(dict, convert = F)
  pydict
}

# Evaluate a CAVE query, returning NULL only when the server actually truncated
# the result. Warnings raised anywhere else in the stack (a pandas or
# google-api deprecation surfaced through reticulate, say) are passed on and the
# result kept. Previously any warning at all was reported as a row limit, so a
# successful query became NULL under a message pointing at the wrong cause.
#
# `expr` is a promise, evaluated here so its warnings are caught.
drop_if_row_limited <- function(expr) {
  seen=character()
  res=withCallingHandlers(expr, warning=function(w) {
    seen <<- c(seen, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  limited=grepl("Limited query to|row limit", seen)
  for(w in seen[!limited]) warning(w, call. = FALSE)
  if(any(limited)) {
    warning("Synapse query exceeded row limit!")
    return(NULL)
  }
  res
}

flywire_partners_cave <- function(rootid, partners=c("outputs", "inputs"),
                                  cleft.threshold=0,
                                  datastack_name = getOption("fafbseg.cave.datastack_name", "flywire_fafb_production"),
                                  synapse_table=NULL,
                                  fafbseg_colnames=TRUE, ...) {
  checkmate::assert_integerish(cleft.threshold,
                               lower = 0L, upper = 255L, len = 1)
  partners=match.arg(partners)
  fac=flywire_cave_client(datastack_name=datastack_name)
  if(is.null(synapse_table)) {
    synapse_table=fac$info$get_datastack_info()[['synapse_table']]
    if(!isTRUE(nzchar(synapse_table)))
      stop("Unable to identify synapse table for datastack: ", datastack_name)
  }
  dict=list(as.list(as.character(rootid)))
  names(dict)=ifelse(partners=="outputs", "pre_pt_root_id", "post_pt_root_id")
  res=drop_if_row_limited(
    flywire_cave_query(datastack_name = datastack_name,
                       table = synapse_table,
                       filter_in_dict=cavedict_rtopy(dict),
                       ...))
  if(is.null(res)) return(res)
  # FIXME - integrate into CAVE query
  if(cleft.threshold>0)
    res=res[res$cleft_score>cleft.threshold,,drop=FALSE]

  if(fafbseg_colnames) {
    colnames(res)[1]='offset'
    colnames(res)=sub("pt_supervoxel_id", "svid", colnames(res))
    colnames(res)=sub("pt_root_id", "id", colnames(res))
    colnames(res)[colnames(res)=='connection_score']='scores'
    colnames(res)[colnames(res)=='cleft_score']='cleft_scores'
  }
  res
}


# per-datastack voxel resolution of a synapse (or other) table, memoised so we
# only hit the metadata endpoint once per table/datastack. NULL when the table
# reports no voxel_resolution (treated as nm elsewhere).
synapse_table_voxel_resolution <- memoise::memoise(function(
    table,
    datastack_name = getOption("fafbseg.cave.datastack_name", "flywire_fafb_production")) {
  fac=flywire_cave_client(datastack_name=datastack_name)
  info=tryCatch(fac$materialize$get_table_metadata(table), error=function(e) NULL)
  info[['voxel_resolution']]
}, ~memoise::timeout(3600))


# Validate an nm bounding box and convert to the voxel resolution that CAVE's
# synapse_query expects. vd=NULL means the table is already in nm (identity).
# Returns a 2x3 numeric matrix (rows min/max, cols x/y/z).
cave_bbox_nm2vox <- function(bounding_box, vd=NULL) {
  bb=nat::boundingbox(bounding_box)
  if(is.null(bb) || !all(dim(bb)==c(2,3)))
    stop("bounding_box must resolve to a 2x3 (min/max) matrix!")
  bb=if(is.null(vd)) bb else flywire_nm2raw(bb, vd=vd)
  matrix(as.numeric(bb), nrow=2L, ncol=3L)
}

# Split an nm bounding box into n contiguous slabs along its longest axis.
# Returns a list of 2x3 (min/max) matrices. Slabs share cut planes; because the
# CAVE spatial filter is inclusive at both ends, callers must de-duplicate the
# combined result by synapse id to drop synapses sitting exactly on a seam.
cave_bbox_split <- function(bounding_box, n) {
  bb=matrix(as.numeric(nat::boundingbox(bounding_box)), nrow=2L, ncol=3L)
  n=as.integer(n)
  if(n<=1L) return(list(bb))
  ax=which.max(bb[2,]-bb[1,])
  br=seq(bb[1,ax], bb[2,ax], length.out=n+1L)
  lapply(seq_len(n), function(i) {
    s=bb; s[1,ax]=br[i]; s[2,ax]=br[i+1L]; s
  })
}

# Cheap server-side row count for a spatial synapse query (no rows transferred).
# bbox_vox is the 2x3 voxel-resolution matrix as passed to synapse_query.
cave_synapse_count <- function(fac, synapse_table, bbox_vox, column, version) {
  fsd=reticulate::dict()
  fsd[[column]]=reticulate::np_array(bbox_vox)
  n=reticulate::py_call(fac$materialize$query_table, table=synapse_table,
                        filter_spatial_dict=fsd, get_counts=TRUE,
                        materialization_version=version)
  as.double(reticulate::py_to_r(n))
}


#' Query flywire/CAVE synapses within a bounding box or 3D surface
#'
#' @description \code{flywire_synapse_query} fetches synapses from the CAVE
#'   materialisation engine, optionally restricted to given pre-/postsynaptic
#'   partners and/or to a spatial region defined by a bounding box or an
#'   arbitrary 3D surface. It wraps the Python
#'   \code{fac$materialize$synapse_query} method.
#'
#' @details Spatial arguments (\code{bounding_box}, \code{surf}) are supplied in
#'   \bold{nanometres}, the standard \code{nat} unit. The CAVE
#'   \code{synapse_query} endpoint expects the bounding box in the synapse
#'   table's own voxel resolution, so \code{flywire_synapse_query} looks that
#'   resolution up from the table metadata (per datastack) and converts nm ->
#'   voxels before the call. Passing an nm bounding box straight to
#'   \code{synapse_query} would silently inflate the region (e.g. ~4x in x/y and
#'   ~40x in z for FAFB) and try to pull far more synapses than intended, which
#'   can crash the Python session; converting first avoids that.
#'
#'   When \code{surf} is supplied its \code{\link[nat]{boundingbox}} is used to
#'   restrict the server-side query and the returned synapses are then filtered
#'   with \code{\link[nat]{pointsinside}} so that only those whose
#'   \code{bounding_box_column} position actually lies inside the surface are
#'   kept. \code{surf} may be any object \code{pointsinside} understands
#'   (\code{\link[nat]{hxsurf}}, \code{\link[rgl]{mesh3d}},
#'   \code{\link[nat]{boundingbox}}). Note that \code{surf} must be in the same
#'   space as the segmentation (e.g. FlyWire space, \emph{not} FAFB14) since CAVE
#'   returns coordinates in that space.
#'
#'   The CAVE server truncates large results to a row limit and reports this on
#'   the Python console rather than as an R warning. Set \code{fetch_all_rows=TRUE}
#'   to retrieve everything. For a spatial query (\code{bounding_box} or
#'   \code{surf}, with no \code{pre_ids}/\code{post_ids}) this is done by
#'   \emph{tiling}: a cheap server-side count picks a number of slabs so each
#'   holds fewer than \code{slab_size} rows, the bounding box is split along its
#'   longest axis, and each slab is fetched in a single un-paged request (a slab
#'   that unexpectedly overflows is bisected and retried). This is much faster
#'   than offset paging over one huge region, where the server re-scans and
#'   discards the skipped rows on every page. Because neighbouring slabs share an
#'   (inclusive) cut plane, the combined result is de-duplicated by synapse id.
#'   Other \code{fetch_all_rows} queries (e.g. restricted to \code{pre_ids}) fall
#'   back to offset paging with \code{limit} as the page size (default 100000).
#'
#' @param pre_ids,post_ids Optional root ids restricting the query to these
#'   presynaptic and/or postsynaptic partners (in any form acceptable to
#'   \code{\link{flywire_ids}}).
#' @param bounding_box A 2x3 matrix (rows min/max, columns x/y/z) or any object
#'   accepted by \code{\link[nat]{boundingbox}}, in nm. Ignored when \code{surf}
#'   is supplied.
#' @param bounding_box_column Which synapse position column the bounding
#'   box/surface filter applies to (default \code{"post_pt_position"}).
#' @param surf A 3D region (mesh/surface/bounding box) inside which synapse
#'   positions must lie. Its bounding box restricts the server-side query and
#'   \code{\link[nat]{pointsinside}} does the exact filtering. See Details.
#' @param invert_surf When \code{TRUE} keep synapses \emph{outside} \code{surf}
#'   rather than inside.
#' @param cleft.threshold Only keep synapses with \code{cleft_score} above this
#'   value (0-255, default 0 i.e. no filtering).
#' @param remove_autapses Whether to drop synapses where pre and post root id
#'   are identical (default \code{TRUE}).
#' @param synapse_table Name of the synapse table. The default (\code{NULL})
#'   resolves the datastack's synapse table automatically.
#' @param limit Optional maximum number of rows to return.
#' @param fetch_all_rows Fetch all rows even when the server would otherwise
#'   truncate the result. Spatial queries are tiled into slabs; other queries are
#'   paged (see Details).
#' @param slab_size Target maximum number of rows per slab when tiling a large
#'   spatial \code{fetch_all_rows} query (default 5e5). See Details.
#' @param fafbseg_colnames When \code{TRUE} (default) rename CAVE columns to
#'   fafbseg conventions (e.g. \code{pt_root_id} -> \code{id}).
#' @param progress Whether to show a progress bar while fetching a large
#'   \code{fetch_all_rows} query (default \code{interactive()}).
#' @inheritParams flywire_cave_query
#'
#' @return A \code{tibble} of synapses, or \code{NULL} when the server truncated
#'   an over-large query (see \code{fetch_all_rows}).
#' @seealso \code{\link{flywire_cave_query}} for general CAVE table queries and
#'   \code{\link{flywire_partners}} / \code{\link{flywire_partner_summary}} for
#'   partner-centric synapse queries (which also support \code{surf} filtering).
#' @export
#' @importFrom nat boundingbox pointsinside xyzmatrix
#' @examples
#' \dontrun{
#' # all synapses of a neuron within a neuropil surface (FlyWire space)
#' library(nat)
#' syn=flywire_synapse_query(pre_ids="720575940621039145",
#'   surf=subset(some.flywire.surf, "LH_R"))
#'
#' # explicit bounding box in nm
#' bb=boundingbox(rbind(c(4e5,1.6e5,1e5), c(4.2e5,1.8e5,1.2e5)))
#' syn=flywire_synapse_query(bounding_box=bb)
#'
#' # works with other datastacks e.g. from the aedes package
#' syn=flywire_synapse_query(pre_ids=id, surf=roi,
#'   datastack_name="my_datastack")
#' }
flywire_synapse_query <- function(pre_ids=NULL, post_ids=NULL,
                                  bounding_box=NULL,
                                  bounding_box_column=c("post_pt_position",
                                                        "pre_pt_position"),
                                  surf=NULL, invert_surf=FALSE,
                                  cleft.threshold=0, remove_autapses=TRUE,
                                  synapse_table=NULL,
                                  version=NULL, timestamp=NULL,
                                  limit=NULL, fetch_all_rows=FALSE,
                                  slab_size=5e5L,
                                  datastack_name = getOption("fafbseg.cave.datastack_name", "flywire_fafb_production"),
                                  fafbseg_colnames=TRUE, progress=interactive(), ...) {
  bounding_box_column=match.arg(bounding_box_column)
  checkmate::assert_integerish(cleft.threshold, lower=0L, upper=255L, len=1)
  fac=flywire_cave_client(datastack_name=datastack_name)
  if(is.null(synapse_table)) {
    synapse_table=fac$info$get_datastack_info()[['synapse_table']]
    if(!isTRUE(nzchar(synapse_table)))
      stop("Unable to identify synapse table for datastack: ", datastack_name)
  }
  # per-datastack voxel resolution so we can talk nm to the user while the
  # server works in voxels
  vd=synapse_table_voxel_resolution(synapse_table, datastack_name = datastack_name)
  isnm=is.null(vd) || isTRUE(all.equal(as.numeric(vd), c(1,1,1)))

  # a surface implies a bounding box (in nm) for the server-side query
  if(!is.null(surf) && is.null(bounding_box))
    bounding_box=boundingbox(surf)

  py_bounding_box=NULL
  if(!is.null(bounding_box))
    py_bounding_box=reticulate::np_array(
      cave_bbox_nm2vox(bounding_box, vd=if(isnm) NULL else vd))

  pre_ids=if(is.null(pre_ids)) NULL else rids2pyint(flywire_ids(pre_ids, must_work=TRUE))
  post_ids=if(is.null(post_ids)) NULL else rids2pyint(flywire_ids(post_ids, must_work=TRUE))

  version=flywire_version(version, datastack_name = datastack_name)
  pytimestamp=if(is.null(timestamp)) NULL
    else ts2pydatetime(flywire_timestamp(timestamp=timestamp,
                                         datastack_name = datastack_name))

  # synapse_query() reports server-side truncation on stdout (not as an R
  # warning), so we capture it to detect a limited query. A single request for a
  # single spatial slab. Returns list(df, limited).
  run_slab <- function(pybb, lim, offset=0L) {
    df=NULL
    pymsg <- reticulate::py_capture_output({
      df <- reticulate::py_call(fac$materialize$synapse_query,
                                pre_ids=pre_ids, post_ids=post_ids,
                                bounding_box=pybb,
                                bounding_box_column=bounding_box_column,
                                synapse_table=synapse_table,
                                remove_autapses=remove_autapses,
                                materialization_version=version,
                                timestamp=pytimestamp,
                                limit=lim, offset=offset, ...)
      df <- pandas2df(df, tibble=TRUE)
    })
    limited=isTRUE(grepl("Limited query to", pymsg))
    # drop benign caveclient notices (e.g. numexpr/pandas engine switch) that are
    # printed to stdout but do not indicate a problem
    if(nzchar(pymsg)) {
      keep=grep("numexpr|Engine has switched|Limited query to|return df\\.query",
                strsplit(pymsg, "\n", fixed=TRUE)[[1]],
                value=TRUE, invert=TRUE)
      pymsg=paste(keep[nzchar(keep)], collapse="\n")
    }
    if(!limited && nzchar(pymsg)) warning(pymsg)
    list(df=df, limited=limited)
  }

  # Tiling path: for a large spatial sweep (no pre/post id restriction) we split
  # the bounding box into slabs each expected to return < slab_size rows and
  # fetch each in a single un-paged request. This avoids the quadratic cost of
  # offset paging over one huge region (the server re-scans and discards `offset`
  # rows on every page) and never trips the server's over-large-response failure.
  do_tile=isTRUE(fetch_all_rows) && !is.null(bounding_box) &&
    is.null(pre_ids) && is.null(post_ids)
  if(do_tile) {
    slab_size=as.integer(slab_size)
    # cheap server-side count to choose the initial number of slabs, targeting
    # ~80% of slab_size per slab to leave headroom for uneven synapse density
    total=cave_synapse_count(fac, synapse_table,
                             cave_bbox_nm2vox(bounding_box, vd=if(isnm) NULL else vd),
                             bounding_box_column, version)
    nslab=max(1L, as.integer(ceiling(total/(slab_size*0.8))))
    boxes=cave_bbox_split(bounding_box, nslab)
    pb=NULL
    if(isTRUE(progress) && total>0) {
      pb=progress::progress_bar$new(total=round(total), clear=FALSE, show_after=1,
        format="  flywire_synapse_query [:bar] :syn/:tot synapses :percent")
      on.exit(try(pb$terminate(), silent=TRUE), add=TRUE)
    }
    dfs=list(); got=0
    while(length(boxes)>0) {
      bb1=boxes[[1]]; boxes[[1]]=NULL
      pybb=reticulate::np_array(cave_bbox_nm2vox(bb1, vd=if(isnm) NULL else vd))
      r=run_slab(pybb, lim=slab_size)
      if(isTRUE(r$limited)) {
        # a denser-than-expected slab overflowed slab_size: bisect and retry
        boxes=c(cave_bbox_split(bb1, 2L), boxes)
        next
      }
      dfs[[length(dfs)+1]]=r$df
      got=got+(if(is.data.frame(r$df)) nrow(r$df) else 0)
      if(!is.null(pb))
        pb$tick(if(is.data.frame(r$df)) nrow(r$df) else 0,
                tokens=list(syn=got, tot=round(total)))
    }
    res=bind_pages(dfs)
    # slabs share cut planes and the spatial filter is inclusive both ends, so
    # drop synapses counted twice on a seam (id is the unique annotation id)
    if(is.data.frame(res) && "id" %in% colnames(res))
      res=dplyr::distinct(res, .data$id, .keep_all=TRUE)
  } else {
    # Non-tiled path: a single request, or offset paging when fetch_all_rows is
    # requested for a non-spatial query (e.g. only pre/post ids). An unbounded
    # first page over a large region can overwhelm the backend (HTTP 502), so
    # when paging without an explicit limit use a sensible chunk size.
    if(fetch_all_rows && is.null(limit)) limit=100000L
    offset=0L
    dfs=list()
    pb=NULL
    if(isTRUE(progress) && isTRUE(fetch_all_rows)) {
      pb=progress::progress_bar$new(total=NA, clear=FALSE, show_after=1,
        format="  flywire_synapse_query: :syn synapses (:pages pages) :spin")
      on.exit(try(pb$terminate(), silent=TRUE), add=TRUE)
    }
    repeat {
      r=run_slab(py_bounding_box, lim=limit, offset=offset)
      df=r$df; limited=r$limited
      dfs[[length(dfs)+1]]=df
      if(!is.null(pb))
        pb$tick(tokens=list(syn=sum(sapply(dfs, nrow)), pages=length(dfs)))
      if(limited && fetch_all_rows && nrow(df)>0) { offset=offset+nrow(df); next }
      if(limited && is.null(limit) && !fetch_all_rows)
        warning("Synapse query truncated by the server row limit!\n",
                "Narrow the query (bounding box / ids) or set fetch_all_rows=TRUE.")
      break
    }
    res=if(length(dfs)==1) dfs[[1]] else bind_pages(dfs)
  }
  if(is.null(res) || nrow(res)==0) return(res)

  if(cleft.threshold>0 && "cleft_score" %in% colnames(res))
    res=res[res$cleft_score>cleft.threshold,,drop=FALSE]

  # exact surface filtering in nm space
  if(!is.null(surf)) {
    if(!bounding_box_column %in% colnames(res))
      stop("Cannot filter by `surf`: column `", bounding_box_column,
           "` is not present in the synapse query result.")
    xyz=xyzmatrix(res[[bounding_box_column]])
    if(!isnm) xyz=flywire_raw2nm(xyz, vd=vd)
    inside=pointsinside(xyz, surf)
    if(invert_surf) inside=!inside
    res=res[inside,,drop=FALSE]
  }

  if(fafbseg_colnames) {
    colnames(res)[colnames(res)=="id"]='offset'
    colnames(res)=sub("pt_supervoxel_id", "svid", colnames(res))
    colnames(res)=sub("pt_root_id", "id", colnames(res))
    colnames(res)[colnames(res)=='connection_score']='scores'
    colnames(res)[colnames(res)=='cleft_score']='cleft_scores'
  }
  res
}

# retained in case it is useful somewhere else ...
update_rootids <- function(rootids, svids) {
  stopifnot(bit64::is.integer64(rootids))
  stopifnot(bit64::is.integer64(svids))
  outofdate=!flywire_islatest(rootids)
  if(any(outofdate)) {
    rootids[outofdate]=flywire_rootid(svids[outofdate], integer64 = TRUE)
  }
  rootids
}


cave_latestid <- function(rootid, integer64=FALSE, timestamp=NULL,
                          datastack_name = getOption("fafbseg.cave.datastack_name", "flywire_fafb_production")) {
  fac=flywire_cave_client(datastack_name=datastack_name)
  rid=ngl_segments(rootid, as_character=T)
  if(length(rid)!=1 || !valid_id(rid))
    stop("cave_latestid expects a single valid rootid")
  # get a single python int via a python list
  pyids=rids2pyint(rid)
  pyid=pyids[0]
  res=reticulate::py_call(fac$chunkedgraph$get_latest_roots, pyid, timestamp_future=timestamp)
  newids=pyids2bit64(res, as_character = !integer64)
  newids
}


ts2pydatetime <- function(x) {
  if(inherits(x, 'datetime.datetime'))
    return(x)
  dt=reticulate::import('datetime')
  x2=as.numeric(as.POSIXlt(x, origin='1970-01-01', "UTC"))
  utc=dt$timezone$utc
  # better to make timezone explicit so no conversion issues later
  reticulate::py_call(dt$datetime$fromtimestamp, x2, utc)
}

# a function to return a python function!
# memoisation saves a few ms
pyslice <- memoise::memoise(function() {
  reticulate::py_run_string(local = T, paste0(
    "def pyslice(x,i):\n",
    "  return x[i]\n",
    "\n"))
})

cave_get_delta_roots <- function(timestamp_past, timestamp_future=Sys.time()) {
  fcc = flywire_cave_client()
  if (is.numeric(timestamp_future))
    timestamp_future = Sys.time() + timestamp_future
  if (is.numeric(timestamp_past))
    timestamp_past = timestamp_future + timestamp_past
  res = tryCatch(
    reticulate::py_call(
      fcc$chunkedgraph$get_delta_roots,
      timestamp_past = ts2pydatetime(timestamp_past),
      timestamp_future = ts2pydatetime(timestamp_future)
    ),
    error = function(e) {
      warning(e)
      list(old = character(), new = character())
    }
  )
  pyslice <- pyslice()$pyslice
  resl <- if (is.list(res))
    res
  else
    list(old = pyids2bit64(reticulate::py_call(pyslice, res, 0L)),
         new = pyids2bit64(reticulate::py_call(pyslice, res, 1L)))
  attr(resl, 'timestamp_past') = timestamp_past
  attr(resl, 'timestamp_future') = timestamp_future
  resl
}


#' Find standard UTC timestamp for flywire materialisation version or timestamp
#'
#' @details Note that all CAVE timestamps are in UTC. When the \code{timestamp}
#'   argument is a character vector \bold{it is assumed to be in UTC regardless
#'   of any timezone specification}. Unless the input character vector contains
#'   the string "UTC" then a warning will be issued.
#' @param version Integer materialisation version. The special value of
#'   \code{'latest'} means the most recent materialisation according to CAVE.
#' @param timestamp A timestamp to normalise into an R or Python timestamp in
#'   UTC. The special value of \code{'now'} means the current time in UTC.
#' @param convert Whether to convert from Python to R timestamp (default:
#'   \code{TRUE})
#' @inheritParams flywire_cave_client
#'
#' @return A POSIXct object or Python datetime object in the UTC timezone.
#' @export
#' @family cave-queries
#' @examples
#' \donttest{
#' ts=flywire_timestamp(349)
#' ts
#' # As a unix timestamp (number of seconds since 00:00 on 1970-01-01)
#' as.numeric(ts)
#' tsp=flywire_timestamp(349, convert=FALSE)
#' # should be same as the numeric timestamp above
#' tsp$timestamp()
#'
#' flywire_timestamp(timestamp="2022-08-28 17:04:49 UTC")
#'
#' # nb this will return the current time *in UTC* regardless of your timezone
#' flywire_timestamp(timestamp="now")
#' }
#' \dontrun{
#' # same but gives a warning
#' flywire_timestamp(timestamp="2022-08-28 17:04:49")
#' }
flywire_timestamp <- function(version=NULL, timestamp=NULL, convert=TRUE,
                              datastack_name = getOption("fafbseg.cave.datastack_name", "flywire_fafb_production")) {
  nargs=2L-sum(is.null(timestamp), is.null(version))
  # as a convenience for programmers
  if(nargs==0) return(NULL)
  if(nargs==2)
    stop("You must specify only one of version or timestamp")
  if(!is.null(timestamp)) {
    if(is.character(timestamp) && isTRUE(timestamp=="now"))
      timestamp=Sys.time()
    # if we have a POSIXt timestamp then convert to numeric to remove timezone
    if(inherits(timestamp, 'POSIXt'))
      timestamp=as.numeric(timestamp)
    timestamp <- if(is.numeric(timestamp)) {
      # nb as.numeric in case we have eg integer64
      as.POSIXct(as.numeric(timestamp), tz = 'UTC', origin='1970-01-01')
    } else if(is.character(timestamp)) {
      # a little tricky since any timezone information in string will be ignored
      if(!all(grepl("UTC", timestamp)))
        warning("Assuming that timezone is UTC for character vector input")
      as.POSIXct(timestamp, tz = 'UTC')
    } else if(inherits(timestamp, 'datetime.datetime')) {
      # python timestamp
      return(if(convert) cgtimestamp2posixct(timestamp) else timestamp)
    } else stop("Unsupported timezone class: ",
                paste(class(timestamp), collapse = ','))
    return(if(convert) timestamp else ts2pydatetime(timestamp))
  }

  fac=flywire_cave_client(datastack_name = datastack_name)
  version=flywire_version(version, datastack_name = datastack_name)
  res=tryCatch(
    reticulate::py_call(fac$materialize$get_timestamp, version),
    error=function(e) {
    stop("Unable to find version: ", version, " for dataset ", datastack_name,"\nDetails:\n", as.character(e), call. = F)
  })
  if(convert) cgtimestamp2posixct(res) else res
}

flywire_version <- function(version=c('latest', 'earliest', 'first', 'available', 'all'),
                            must_work=TRUE,
                            datastack_name = getOption("fafbseg.cave.datastack_name", "flywire_fafb_production")) {
  if(is.null(version)) return(NULL)
  if(length(version)==1 && is.na(version)) version='latest'
  # see if this e.g. a string like "783"
  if(length(version)==1 && !is.na(suppressWarnings(as.integer(version))))
    version=as.integer(version)
  if(is.character(version)) {
    version=match.arg(version)
    fac=flywire_cave_client(datastack_name = datastack_name)

    version <- if(version=='latest')
      fac$materialize$version
    else if(version=='earliest')
      min(fac$materialize$get_versions())
    else if(version=='first')
      min(fac$materialize$get_versions(expired=TRUE))
    else if(version=='all')
      fac$materialize$get_versions(expired=TRUE)
    else if(version=='available')
      fac$materialize$get_versions()
  } else {
    version=checkmate::asInt(version)
    if(must_work) {
      fac=flywire_cave_client(datastack_name = datastack_name)
      if(!version %in% fac$materialize$get_versions(expired=TRUE))
        stop("version: ", version, " is not valid version for datastack: ",
             fac$info$datastack_name)
    }
  }
  as.integer(version)
}
