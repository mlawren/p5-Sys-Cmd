package Sys::Cmd::Process;
use v5.18;
use warnings;
use Carp            qw[];
use Errno           qw[ECHILD EINTR];
use Log::Any        qw[$log];
use POSIX           qw[WNOHANG];
use Sys::Cmd::Error qw[throw];

our $VERSION = 'v0.986.5';

### START Class::Inline ### v0.0.2 rev=main-v0.0.1-5-gd11586a-dirty
require Carp;
our ( @_CLASS, $_FIELDS, %_NEW );

sub new {
    my $class = shift;
    my $CLASS = ref $class || $class;
    $_NEW{$CLASS} //= do {
        no strict 'refs';
        my $proxy = $CLASS . '::__CONSTRUCTION';
        @{"${proxy}::ISA"}     = ($CLASS);
        *{"${proxy}::DESTROY"} = sub { };
        my ( %seen, @new, @build );
        my @possible = ($CLASS);
        while (@possible) {
            my $c = shift @possible;
            push @new,   $c . '::_NEW'  if exists &{ $c . '::_NEW' };
            push @build, $c . '::BUILD' if exists &{ $c . '::BUILD' };
            $seen{$c}++;
            if ( exists &{ $c . '::DOES' } ) {
                push @possible, grep { not $seen{$_}++ } $c->DOES('*');
            }
            push @possible, grep { not $seen{$_}++ } @{ $c . '::ISA' };
        }
        [ [ reverse(@new) ], [ reverse(@build) ], $proxy ];
    };
    my $self = { @_ ? @_ > 1 ? @_ : %{ $_[0] } : () };
    bless $self, $_NEW{$CLASS}->[2];
    my $attrs = { map { ( $_ => 1 ) } keys %$self };
    map { $self->$_($attrs) } @{ $_NEW{$CLASS}->[0] };
    {
        local $Carp::CarpLevel = 3;
        Carp::carp("Sys::Cmd::Process: unexpected argument '$_'")
          for keys %$attrs
    }
    map { $self->$_ } @{ $_NEW{$CLASS}->[1] };
    bless $self, $CLASS if ref $self eq $_NEW{$CLASS}->[2];
    $self;
}

sub _NEW {
    CORE::state $fix_FIELDS = do {
        $_FIELDS = { @_CLASS > 1 ? @_CLASS : %{ $_CLASS[0] || {} } };
        $_FIELDS = $_FIELDS->{'FIELDS'} if exists $_FIELDS->{'FIELDS'};
    };
    if ( my @missing = grep { not exists $_[0]->{$_} } 'cmd', 'pid', 'stderr',
        'stdin', 'stdout' )
    {
        Carp::croak( 'Sys::Cmd::Process required initial argument(s): '
              . join( ', ', @missing ) );
    }
    $_[0]{'_ret'} = eval { $_FIELDS->{'_ret'}->{'isa'}->( $_[0]{'_ret'} ) }
      if exists $_[0]{'_ret'};
    delete $_[0]{'_ret'} || Carp::confess( 'Sys::Cmd::Process _ret: ' . $@ )
      if $@;
    $_[0]{'cmd'} = eval { $_FIELDS->{'cmd'}->{'isa'}->( $_[0]{'cmd'} ) };
    delete $_[0]{'cmd'} || Carp::confess( 'Sys::Cmd::Process cmd: ' . $@ )
      if $@;
    $_[0]{'pid'} = eval { $_FIELDS->{'pid'}->{'isa'}->( $_[0]{'pid'} ) };
    delete $_[0]{'pid'} || Carp::confess( 'Sys::Cmd::Process pid: ' . $@ )
      if $@;
    map { delete $_[1]->{$_} } 'cmd', 'pid', 'status', 'stderr', 'stdin',
      'stdout';
}

sub __RO {
    my ( undef, undef, undef, $sub ) = caller(1);
    Carp::confess("attribute $sub is read-only");
}

sub _ret {
    if ( @_ > 1 ) {
        $_[0]{'_ret'} = eval { $_FIELDS->{'_ret'}->{'isa'}->( $_[1] ) };
        delete $_[0]{'_ret'}
          || Carp::confess( 'invalid (Sys::Cmd::Process::_ret) value: ' . $@ )
          if $@;
    }
    $_[0]{'_ret'} //= eval {
        $_FIELDS->{'_ret'}->{'isa'}
          ->( $_FIELDS->{'_ret'}->{'default'}->( $_[0] ) );
    };
    delete $_[0]{'_ret'}
      || Carp::confess( 'invalid (Sys::Cmd::Process::_ret) default: ' . $@ )
      if $@;
    $_[0]{'_ret'};
}
sub has__ret { exists $_[0]{'_ret'} }
sub cmd      { __RO() if @_ > 1; $_[0]{'cmd'} // undef }

sub core {
    __RO() if @_ > 1;
    $_[0]{'core'} //= $_FIELDS->{'core'}->{'default'}->( $_[0] );
}

sub exit {
    __RO() if @_ > 1;
    $_[0]{'exit'} //= $_FIELDS->{'exit'}->{'default'}->( $_[0] );
}
sub has_exit { exists $_[0]{'exit'} }
sub pid      { __RO() if @_ > 1; $_[0]{'pid'} // undef }

sub signal {
    __RO() if @_ > 1;
    $_[0]{'signal'} //= $_FIELDS->{'signal'}->{'default'}->( $_[0] );
}

sub status {
    if ( @_ > 1 ) { $_[0]{'status'} = $_[1] }
    $_[0]{'status'} //= $_FIELDS->{'status'}->{'default'};
}
sub stderr { __RO() if @_ > 1; $_[0]{'stderr'} // undef }
sub stdin  { __RO() if @_ > 1; $_[0]{'stdin'}  // undef }
sub stdout { __RO() if @_ > 1; $_[0]{'stdout'} // undef }
@_CLASS = grep 1,    ### END Class::Inline ###
  {
    cmd => {
        isa => sub {
            ref $_[0] eq 'ARRAY' || throw("cmd must be ARRAYREF");
            @{ $_[0] }           || throw("Missing cmd elements");
            if ( grep { !defined $_ } @{ $_[0] } ) {
                throw('cmd array cannot contain undef elements');
            }
            $_[0];
        },
        required => 1,
    },
    pid => {
        is  => 'ro',
        isa => sub {
            my $pid = $_[0];
            ( defined $pid && $pid =~ /\A[1-9][0-9]*\z/ )
              || throw('pid must be int>0');
            $pid + 0;
        },
        required => 1,
    },
    stdin => {
        is       => 'ro',
        required => 1,
    },
    stdout => {
        is       => 'ro',
        required => 1,
    },
    stderr => {
        is       => 'ro',
        required => 1,
    },
    _ret => {
        is  => 'rw',
        isa => sub {
            defined( $_[0] ) or die "_ret must be defined!\n";
            $_[0];
        },
        init_arg  => undef,
        predicate => 1,
        default   => sub {
            throw(
                'Process core/exit/signal values invalid before wait_child()');
        },
    },
    exit => {
        is        => 'ro',
        init_arg  => undef,
        predicate => 1,
        default   => sub { my $r = $_[0]->_ret; $r < 0 ? $r : $r >> 8 },
    },
    signal => {
        is       => 'ro',
        init_arg => undef,
        default  => sub { $_[0]->_ret & 127 },
    },
    core => {
        is       => 'ro',
        init_arg => undef,
        default  => sub { $_[0]->_ret & 128 },
    },
    status => {
        is      => 'rw',
        default => 'Started',
    },
  };

sub BUILD {
    my $self = shift;
    $log->info( $self->status,
        { cmd => $self->cmd, pid => $self->pid, pppid => $$ } );

}

sub cmdline {
    my $self = shift;
    if (wantarray) {
        return @{ $self->cmd };
    }
    else {
        return join( ' ', @{ $self->cmd } );
    }
}

sub close {
    my $self = shift;

    foreach my $h (qw/stdin stdout stderr/) {

        # may not be defined during global destruction
        my $fh = $self->$h or next;
        $fh->opened        or next;
        if ( $h eq 'stderr' ) {
            warn sprintf( '[%d] uncollected stderr: %s', $self->pid, $_ )
              for $self->stderr->getlines;
        }
        $fh->close || Carp::carp "error closing $h: $!";
    }

    return;
}

sub wait_child {
    my $self  = shift;
    my $state = $self->_wait_child(0);
    return 0 if $state ne 'reaped';
    return not( $self->exit or $self->signal );
}

sub is_alive {
    my $self = shift;
    return 0 if $self->has__ret;
    return $self->_wait_child(WNOHANG) eq 'running';
}

sub _wait_child {
    my ( $self, $flags ) = @_;
    my $pid = $self->pid;
    return 'reaped' if $self->has__ret;

    my $ret = -1;    # default means: bad execution for some reasons

    local $?;
    local $!;

    my $reaped;
    do {
        $reaped = waitpid $pid, $flags;
    } while ( $reaped == -1 && $! == EINTR );

    if ( $reaped == 0 ) {
        return 'running';
    }
    elsif ( ( $flags & WNOHANG ) && $reaped == -1 && $! == ECHILD ) {
        return 'unknown';
    }
    elsif ( $reaped != $pid ) {
        warn
          sprintf( 'Could not reap child process %d (waitpid returned: %d): %s',
            $pid, $reaped, $! );
    }
    elsif ( $? == -1 ) {

        # So waitpid returned a PID but then sets $? to this
        # strange value? (Strange in that tests randomly show it to
        # be invalid.) Most likely a perl bug; I think that waitpid
        # got interrupted and when it restarts/resumes the status
        # is lost.
        #
        # See http://www.perlmonks.org/?node_id=641620 for a
        # possibly related discussion.
        #
        # However, since I localised $? and $! above I haven't seen
        # this problem again, so I hope that is a good enough work
        # around. Lets warn any way so that we know when something
        # dodgy is going on.
        warn __PACKAGE__
          . ' received invalid child exit status for pid '
          . $pid
          . ' Treating as a failed wait';
    }
    else {
        $ret = $?;
    }

    $self->_ret($ret);

    $self->status(
        do {
            if ( $self->signal != 0 ) {
                $log->warn(
                    'Killed',
                    {
                        cmd    => $self->cmd,
                        pid    => $self->pid,
                        signal => $self->signal,
                        core   => $self->core
                    }
                );
            }
            elsif ( $self->exit != 0 ) {
                $log->warn(
                    'Non-zero exit',
                    {
                        cmd  => $self->cmd,
                        pid  => $self->pid,
                        exit => $self->exit
                    }
                );
            }
            else {
                $log->info(
                    'Terminated',
                    {
                        pid => $self->pid,
                    }
                );
            }
        }
    );

    return 'reaped';
}

sub DESTROY {
    my $self = shift;
    $self->close;
    $self->wait_child;
}

1;

__END__

=head1 NAME

Sys::Cmd::Process - process interaction object for Sys::Cmd

=head1 VERSION

v0.986.5 (yyyy-mm-dd)

=head1 SYNOPSIS

    use Sys::Cmd qw[spawn];

    my $proc = spawn(
        '/usr/bin/cat', '--number',
        {
            dir   => '/',
            input => "x\ny\nz\n",
        }
    );

    while ( my $line = $proc->stdout->getline ) {
        print $line;
    }

    my @errors = $proc->stderr->getlines;
    $proc->wait_child() or warn $proc->status;

    # Or manually read process termination information
    $proc->exit();          # exit status
    $proc->signal();        # signal
    $proc->core();          # core dumped? (boolean)


=head1 DESCRIPTION

The B<Sys::Cmd::Process> class is used by L<Sys::Cmd> to represent a
running process. It holds Input/Output file handles and a few methods
for finalising the process and obtaining exit information.

Process objects come with the following read-only attributes:

=over

=item cmdline() -> @list | $string

In array context returns a list of the command and its arguments.  In
scalar context returns a string of the command and its arguments joined
together by spaces.

=item pid() -> $int

The command's process ID.

=item stdin() -> IO::Handle

The command's I<STDIN> file handle, based on L<IO::Handle> so you can
call print() etc methods on it. Autoflush is automatically enabled on
this handle.

=item stdout() -> IO::Handle

The command's I<STDOUT> file handle, based on L<IO::Handle> so you can
call getline() etc methods on it.

=item stderr() -> IO::Handle

The command's I<STDERR> file handle, based on L<IO::Handle> so you can
call getline() etc methods on it.

=back

Process liveness can be checked without blocking:

=over

=item is_alive() -> $bool

Returns true if the child process is still running. This uses a
non-blocking L<waitpid|http://perldoc.perl.org/functions/waitpid.html>
with C<WNOHANG>. If the child has already exited then this collects the
exit status the same as C<wait_child()> (see below).

=back

Note that a successful liveness check is only a snapshot; the child can
exit immediately afterwards. Checking liveness is not a substitute for
reading the C<stdout()> and C<stderr()> handles: a child blocked
writing to a full pipe is still alive, and an exited child may have
left output unread.

If the child was already reaped elsewhere, such as by a C<SIGCHLD>
handler, C<is_alive()> returns false without changing the stored
process state.

There is one (read/write) attribute that holds a description of the
process state:

=over

=item status() -> string

=over

=item * Started - set at creation time

=item * Terminated - normal process exit

=item * Non-zero exit - unusual process exit

=item * Killed - termination via signal

=back

=back

The C<status()> attribute can also be manually set by users, but
remember that C<wait_child()> overwrites it.

When no more interaction with the process is required, the following
methods are used for cleanup:

=over

=item close()

Close the remaining open filehandles to the child process.

=item wait_child() -> $bool

Wait for the child process to finish using
L<waitpid|http://perldoc.perl.org/functions/waitpid.html> and collect
the exit status. Returns true if the child terminated normally, and
false if it could not be reaped or terminated abnormally. Waits
interrupted by a signal are retried.

=back

After C<wait_child()> or C<is_alive()> call returning false, the
following attributes are also valid:

=over

=item core() -> $bool

A boolean indicating if the process core was dumped.

=item exit() -> $int

The command's exit value.

=item signal() -> $int

The signal number (if any) that terminated the command.

=back

=head2 Logging

Event messages are emitted through L<Log::Any>. C<Started> and
C<Terminated> are logged at C<info> level. C<Non-zero exit> and
C<Killed> are logged at C<warning> level. The status string is the log
message and structured context (C<cmd>, C<pid>, and C<exit>, C<signal>
or C<core> where relevant) are attached as well.

=head1 AUTHOR

Mark Lawrence E<lt>mark@rekudos.netE<gt>

=head1 COPYRIGHT AND LICENSE

Copyright 2011-2026 Mark Lawrence <mark@rekudos.net>

This program is free software; you can redistribute it and/or modify it
under the terms of the GNU General Public License as published by the
Free Software Foundation; either version 3 of the License, or (at your
option) any later version.

