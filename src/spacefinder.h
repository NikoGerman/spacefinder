#ifndef SPACEFINDER_H
#define SPACEFINDER_H

#include <Rinternals.h>

SEXP enclose_points(SEXP u_, SEXP min_width_, SEXP gap_, SEXP give_up_, SEXP distance_,
                    SEXP ellipsoid_);

#endif
