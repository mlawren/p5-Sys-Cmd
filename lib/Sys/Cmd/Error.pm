package Sys::Cmd::Error;
use v5.18;
use warnings;
use Exporter::Tidy other => [qw[throw]];

require Carp;

our $VERSION = 'v0.986.5';

sub throw {
    local $Carp::CarpInternal{'Sys::Cmd'}          = 1;
    local $Carp::CarpInternal{'Sys::Cmd::Error'}   = 1;
    local $Carp::CarpInternal{'Sys::Cmd::Process'} = 1;
    Carp::croak(@_);
}

1;

__END__

=head1 NAME

Sys::Cmd::Error - reporting errors to library user

=head1 SYNOPSIS

    use Sys::Cmd::Error 'throw';

=head1 DESCRIPTION

This module provides a single function:

=over

=item throw($msg)

Calls C<Carp::croak> with C<$Carp::CarpInternal> set to ignore
C<Sys::Cmd> frames, to raise an error at the callers code.

=back

=head1 AUTHOR

Mark Lawrence E<lt>nomad@null.netE<gt>

=head1 COPYRIGHT AND LICENSE

Copyright 2026 Mark Lawrence <nomad@null.net>

This program is free software; you can redistribute it and/or modify it
under the terms of the GNU General Public License as published by the
Free Software Foundation; either version 3 of the License, or (at your
option) any later version.


