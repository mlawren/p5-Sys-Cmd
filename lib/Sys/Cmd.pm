package Sys::Cmd;
use v5.18;

use feature 'state';
use warnings;

use Carp            qw[];
use Cwd             qw[getcwd];
use Encode::Locale  qw[$ENCODING_LOCALE];    # Also Creates the 'locale' alias
use Encode          qw[decode encode resolve_alias];
use Errno           qw[EINTR];
use IO::Handle      qw[];
use Log::Any        qw[$log];
use Proc::FastSpawn qw[];
use Sys::Cmd::Error qw[throw];
use Sys::Cmd::Process;
use Exporter::Tidy _map => {
    run    => sub { Sys::Cmd->run(@_) },
    spawn  => sub { Sys::Cmd->spawn(@_) },
    runsub => sub {
        my $cmd = Sys::Cmd->_syscmd(@_);
        sub { $cmd->run(@_) }
    },
    spawnsub => sub {
        my $cmd = Sys::Cmd->_syscmd(@_);
        sub { $cmd->spawn(@_) }
    },
};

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
        Carp::carp("Sys::Cmd: unexpected argument '$_'") for keys %$attrs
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
    $_[0]{'cmd'} = eval { $_FIELDS->{'cmd'}->{'isa'}->( $_[0]{'cmd'} ) }
      if exists $_[0]{'cmd'};
    delete $_[0]{'cmd'} || Carp::confess( 'Sys::Cmd cmd: ' . $@ ) if $@;
    $_[0]{'dir'} = eval { $_FIELDS->{'dir'}->{'isa'}->( $_[0]{'dir'} ) }
      if exists $_[0]{'dir'};
    delete $_[0]{'dir'} || Carp::confess( 'Sys::Cmd dir: ' . $@ ) if $@;
    $_[0]{'encoding'} =
      eval { $_FIELDS->{'encoding'}->{'isa'}->( $_[0]{'encoding'} ) }
      if exists $_[0]{'encoding'};
    delete $_[0]{'encoding'} || Carp::confess( 'Sys::Cmd encoding: ' . $@ )
      if $@;
    $_[0]{'env'} = eval { $_FIELDS->{'env'}->{'isa'}->( $_[0]{'env'} ) }
      if exists $_[0]{'env'};
    delete $_[0]{'env'} || Carp::confess( 'Sys::Cmd env: ' . $@ ) if $@;
    map { delete $_[1]->{$_} } '_coderef', 'cmd', 'dir', 'encoding', 'env',
      'err', 'exit', 'input', 'out';
}

sub __RO {
    my ( undef, undef, undef, $sub ) = caller(1);
    Carp::confess("attribute $sub is read-only");
}

sub _coderef {
    __RO() if @_ > 1;
    $_[0]{'_coderef'} //= $_FIELDS->{'_coderef'}->{'default'}->( $_[0] );
}
sub cmd { __RO() if @_ > 1; $_[0]{'cmd'} // undef }
sub dir { __RO() if @_ > 1; $_[0]{'dir'} // undef }

sub encoding {
    __RO() if @_ > 1;
    $_[0]{'encoding'} //= eval {
        $_FIELDS->{'encoding'}->{'isa'}
          ->( $_FIELDS->{'encoding'}->{'default'} );
    };
    delete $_[0]{'encoding'}
      || Carp::confess( 'invalid (Sys::Cmd::encoding) default: ' . $@ )
      if $@;
    $_[0]{'encoding'};
}
sub env   { __RO() if @_ > 1; $_[0]{'env'}   // undef }
sub err   { __RO() if @_ > 1; $_[0]{'err'}   // undef }
sub exit  { __RO() if @_ > 1; $_[0]{'exit'}  // undef }
sub input { __RO() if @_ > 1; $_[0]{'input'} // undef }
sub out   { __RO() if @_ > 1; $_[0]{'out'}   // undef }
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
    },
    _coderef => {
        default => sub {
            my $c = $_[0]->cmd // return;
            @$c or return;
            ref( $c->[0] ) eq 'CODE' ? $c->[0] : undef;
        },
    },
    encoding => {
        default => $ENCODING_LOCALE,
        isa     => sub {
            resolve_alias( $_[0] )
              || throw("Unknown Encoding: $_[0]");
            $_[0];
        },
    },
    env => {
        isa => sub {
            ref $_[0] eq 'HASH' || throw("env must be HASHREF");
            $_[0];
        },
    },
    dir => {
        isa => sub {
            -d $_[0] || throw("directory not found: $_[0]");
            $_[0];
        },
    },
    input => {},
    out   => {},
    err   => {},
    exit  => {},
  };

sub _syscmd {
    my $proto  = shift;
    my $class  = __PACKAGE__;
    my %merged = ();

    if ( my $ref = ref $proto ) {
        $class  = $ref;
        %merged = %$proto;
    }

    for my $arg (@_) {
        if ( not defined $arg ) {
            throw('arguments must be defined');
        }
        elsif ( ref $arg eq 'HASH' ) {
            my %next = %$arg;
            if ( exists $next{cmd} ) {
                my $cmd = delete $next{cmd} // throw("cmd must be defined");
                ref $cmd eq 'ARRAY' || throw("cmd must be ARRAYREF");
                throw('arguments must be defined')
                  for grep { not defined } @$cmd;
                $next{cmd} = [ @{ $merged{cmd} // [] }, map { qq{$_} } @$cmd ];
            }
            if ( exists $next{env} ) {
                my $env = delete $next{env} // throw("env must be defined");
                ref $env eq 'HASH' || throw("env must be HASHREF");
                $next{env} = { %{ $merged{env} // {} }, %$env };
            }
            %merged = ( %merged, %next );
        }
        elsif ( ref $arg eq 'CODE' ) {
            $merged{cmd} = [ @{ $merged{cmd} // [] }, $arg ];
        }
        else {    # Stringify things like Path::Tiny or other objects
            $merged{cmd} = [ @{ $merged{cmd} // [] }, qq{$arg} ];
        }
    }

    my $cmd = $merged{cmd} // [];
    state %which;

    if (   @$cmd
        && ( not exists $which{ $cmd->[0] } )
        && ( 'CODE' ne ref $cmd->[0] ) )
    {
        my $cmd0 = $cmd->[0];
        require File::Spec;
        if ( File::Spec->splitdir( $cmd->[0] ) == 1 ) {
            require File::Which;
            $cmd->[0] = File::Which::which( $cmd->[0] )
              || throw( 'command not found: ' . $cmd0 );
        }

        if ( !-x $cmd->[0] ) {
            throw( 'command not executable: ' . $cmd->[0] );
        }

        $which{$cmd0}++;
    }
    return $class->new(%merged);
}

sub _fastspawn {
    my $self = shift;
    $self->cmd // throw('Require non-zero length @cmd');

    # Convert command line
    my $enc = $self->encoding;
    my @cmd =
      map { encode( $enc => $_, Encode::FB_CROAK | Encode::LEAVE_SRC ) }
      @{ $self->cmd };

    # Backup the original 0,1,2 file descriptors
    open my $old_fd0, '<&', 0;
    open my $old_fd1, '>&', 1;
    open my $old_fd2, '>&', 2;

    # Get new handles to descriptors 0,1,2
    my $fd0 = IO::Handle->new_from_fd( 0, 'r' );
    my $fd1 = IO::Handle->new_from_fd( 1, 'w' );
    my $fd2 = IO::Handle->new_from_fd( 2, 'w' );

    # New handles for the child
    my $stdin  = IO::Handle->new;
    my $stdout = IO::Handle->new;
    my $stderr = IO::Handle->new;

    # Pipe our filehandles to new child filehandles
    pipe( my $child_in, $stdin )        || die "pipe: $!";
    pipe( $stdout,      my $child_out ) || die "pipe: $!";
    pipe( $stderr,      my $child_err ) || die "pipe: $!";

    # Make sure that 0,1,2 are inherited (probably are anyway)
    Proc::FastSpawn::fd_inherit( $_, 1 ) for 0, 1, 2;

    # But don't inherit the rest
    Proc::FastSpawn::fd_inherit( fileno($_), 0 )
      for $old_fd0, $old_fd1, $old_fd2,
      $child_in, $child_out, $child_err,
      $stdin,    $stdout,    $stderr;

    # Re-open 0,1,2 by duping the child pipe ends
    open( $fd0, '<&', fileno($child_in) )  || die "open: $!";
    open( $fd1, '>&', fileno($child_out) ) || die "open: $!";
    open( $fd2, '>&', fileno($child_err) ) || die "open: $!";

    # Kick off the new process
    my $pid = eval {
        Proc::FastSpawn::spawn(
            $cmd[0],
            \@cmd,
            [
                map { $_ . '=' . ( defined $ENV{$_} ? $ENV{$_} : '' ) }
                  keys %ENV
            ]
        );
    };
    my $err = $@;

    # Restore our local 0,1,2 to the originals
    open( $fd0, '<&', fileno($old_fd0) ) || die "open: $!";
    open( $fd1, '>&', fileno($old_fd1) ) || die "open: $!";
    open( $fd2, '>&', fileno($old_fd2) ) || die "open: $!";

    # Parent doesn't need to see the child or backup descriptors anymore
    close($_) || warn "close: $!"
      for $old_fd0,
      $old_fd1,
      $old_fd2,
      $child_in,
      $child_out,
      $child_err;

    # Complain if the spawn failed for some reason
    throw($err) if $err;
    throw('Unable to spawn child') unless defined $pid;

    Sys::Cmd::Process->new(
        cmd    => $self->cmd,
        pid    => $pid,
        stdin  => $stdin,
        stdout => $stdout,
        stderr => $stderr
    );
}

sub _fork {
    my $self = shift;
    $self->cmd // throw('Require non-zero length @cmd');
    my @args = @{ $self->cmd };

    my ( $stdin, $stdout, $stderr ) =
      ( IO::Handle->new, IO::Handle->new, IO::Handle->new, );

    pipe( my $child_in, $stdin )        || die "pipe: $!";
    pipe( $stdout,      my $child_out ) || die "pipe: $!";
    pipe( $stderr,      my $child_err ) || die "pipe: $!";

    my $pid = fork();
    if ( !defined $pid ) {
        my $why = $!;
        die "fork: $why";
    }

    if ( $pid > 0 ) {    # parent
        close($_) for
          $child_in,
          $child_out,
          $child_err;

        return Sys::Cmd::Process->new(
            cmd    => $self->cmd,
            pid    => $pid,
            stdin  => $stdin,
            stdout => $stdout,
            stderr => $stderr
        );
    }

    # Child
    $child_err->autoflush(1);

    my $encoding = $self->encoding;
    foreach my $quad (
        [ \*STDERR, '>&=', fileno($child_err), 1 ],
        [ \*STDOUT, '>&=', fileno($child_out), 1 ],
        [ \*STDIN,  '<&=', fileno($child_in),  0 ],
      )
    {
        my ( $fh, $mode, $fileno, $autoflush ) = @$quad;

        open( $fh, $mode, $fileno )
          or print $child_err sprintf "[%d] open %s, %s: %s\n", $pid,
          $fh, $mode, $!;

        binmode $fh, ':encoding(' . $encoding . ')'
          or warn sprintf "[%d] binmode %d(%s) %s: %s", $pid,
          $fileno, $mode, $encoding, $!;

        $fh->autoflush(1) if $autoflush;
    }

    close($_) for
      $stdin,
      $stdout,
      $stderr,
      $child_in,
      $child_out,
      $child_err;

    my $code = shift @args;
    $code->(@args);
    _exit(0);

    #    exec( @{ $self->cmd } );
    #    die "exec: $!";
}

sub _spawn {
    my $self = shift;

    # _run() passes ':raw' so it can use sysread()/syswrite().
    my $layer = shift // ':encoding(' . $self->encoding . ')';
    my $dir   = $self->dir;
    my $cwd;

    if ( defined $dir ) {
        $cwd = getcwd;
        die "getcwd: $!" unless defined $cwd;
    }

    my $proc = eval {
        local %ENV = %ENV;
        my $enc = $self->encoding;
        my $env = $self->env // {};
        for my $key ( keys %$env ) {
            my $val      = $env->{$key};
            my $keybytes = encode( $enc, $key, Encode::FB_CROAK );
            if ( defined $val ) {
                $ENV{$keybytes} = encode( $enc, $val, Encode::FB_CROAK );
            }
            else {
                delete $ENV{$keybytes};
            }
        }

        chdir $dir or die "chdir $dir: $!" if defined $dir;

        $self->_coderef
          ? $self->_fork()
          : $self->_fastspawn();
    };

    my $err = $@;

    my $restore_err;
    if ( defined $dir ) {
        my $ok = chdir $cwd;
        $restore_err = "chdir $cwd: $!" unless $ok;
    }

    die join( '; ', $err, $restore_err ) if $err && defined $restore_err;
    die $restore_err                     if defined $restore_err;
    die $err                             if $err;

    binmode( $proc->stdin,  $layer ) or warn "binmode stdin: $!";
    binmode( $proc->stdout, $layer ) or warn "binmode stdout: $!";
    binmode( $proc->stderr, $layer ) or warn "binmode stderr: $!";

    $proc->stdin->autoflush(1);

    $proc;
}

sub _write_input {
    my ( $self, $proc ) = @_;
    return unless defined( my $input = $self->input );

    local $SIG{PIPE} =
      sub { warn "Broken pipe when writing to:" . $proc->cmdline };

    if ( 'ARRAY' eq ref $input ) {
        $proc->stdin->print(@$input) if @$input;
    }
    elsif ( length $input ) {
        $proc->stdin->print($input);
    }

    $proc->stdin->close;
}

sub _run {
    my $self   = shift;
    my $enc    = $self->encoding;
    my $proc   = $self->_spawn(':raw');
    my $stderr = $proc->stderr;
    my $stdout = $proc->stdout;
    my $stdin  = $proc->stdin;

    # Select idea borrowed from System::Command
    require IO::Select;
    my $read  = IO::Select->new( $stdout, $stderr );
    my $write = IO::Select->new;
    my ( $bytes, $offset ) = ( '', 0 );

    if ( defined( my $input = $self->input ) ) {
        my @parts = 'ARRAY' eq ref $input ? @$input : ($input);
        $bytes = encode( $enc, join( '', @parts ), Encode::FB_CROAK );
        if ( length $bytes ) {
            $write->add($stdin);
        }
        else {
            $stdin->close;
        }
    }
    else {
        $stdin->close;
    }

    my ( $out_bytes, $err_bytes ) = ( '', '' );
    local $SIG{PIPE} =
      sub { warn "Broken pipe when writing to:" . $proc->cmdline };

    while ( $read->count || $write->count ) {
        my ( $ready_read, $ready_write ) =
          IO::Select->select( $read, $write, undef );

        for my $fh (@$ready_write) {
            my $written = syswrite( $fh, $bytes, 4096, $offset );
            if ( !defined $written || !$written ) {
                warn "syswrite: $!" if !defined $written;
                $write->remove($fh);
                $fh->close;
                next;
            }
            $offset += $written;
            if ( $offset >= length $bytes ) {
                $write->remove($fh);
                $fh->close;
            }
        }

        for my $fh (@$ready_read) {
            my $got = sysread( $fh, my $buf, 65_536 );
            if ( !defined $got ) {
                next if $! == EINTR;
                warn "sysread: $!";
                $read->remove($fh);
                $fh->close;
                next;
            }
            if ( !$got ) {
                $read->remove($fh);
                $fh->close;
                next;
            }
            if   ( $fh == $stdout ) { $out_bytes .= $buf }
            else                    { $err_bytes .= $buf }
        }
    }

    my $out_text = decode( $enc, $out_bytes );
    my $err_text = decode( $enc, $err_bytes );
    my $ok       = $proc->wait_child;

    if ( $proc->signal != 0 ) {
        $log->warn(
            'Killed',
            {
                cmd    => $proc->cmd,
                signal => $proc->signal,
                core   => $proc->core
            }
        );
    }
    elsif ( $proc->exit != 0 ) {
        $log->warn(
            'Non-zero exit',
            {
                cmd  => $proc->cmd,
                exit => $proc->exit
            }
        );
    }
    else {
        $log->info(
            'Terminated',
            {
                cmd => $proc->cmd,
                pid => $proc->pid,
            }
        );
    }

    if ( my $ref = $self->exit ) {
        $$ref = $proc->exit;
    }
    elsif ( !$ok ) {
        throw( $err_text . $proc->status );
    }

    if ( my $ref = $self->err ) {
        $$ref = $err_text;
    }
    elsif ( length $err_text ) {
        local @Carp::CARP_NOT = (__PACKAGE__);
        Carp::carp split /(?<=\n)/, $err_text;
    }

    if ( my $ref = $self->out ) {
        $$ref = $out_text;
    }
    elsif ( defined( my $wa = wantarray ) ) {
        return split( /(?<=\n)/, $out_text ) if $wa;
        return $out_text;
    }
}

sub run {
    my $self = shift;
    $self->_syscmd(@_)->_run();
}

sub spawn {
    my $self = shift;
    my $cmd  = $self->_syscmd(@_);
    my $proc = $cmd->_spawn();
    $cmd->_write_input($proc);
    $log->info( $proc->status,
        { cmd => $proc->cmd, pid => $proc->pid, pppid => $$ } );

    return $proc;
}

1;

__END__

=head1 NAME

Sys::Cmd - Run a system command or spawn a process

=head1 VERSION

v0.986.5 (yyyy-mm-dd)

=head1 SYNOPSIS

    use Sys::Cmd qw/run runsub spawn/;

    # One-shot output collection + automatic warn/die
    my $output = run(qw[ls --long]);
    my @XYZ    = run( qw[cat -n], { input => "X\nY\nZ\n", } );
    my ( $out, $err, $exit );
    run( qw[ls FILE_NOT_FOUND],
        {
            out  => \$out,
            err  => \$err,
            exit => \$exit,
        }
    );

    # Repeatable one-shot commands
    my $ls = runsub( 'ls',        # Returns a subref
        {
            dir => '/tmp',
            out => \$out,
        }
    );
    $ls->('--long')                 &&  print $out;
    $ls->({ dir => '/elsewhere'})   &&  print $out;

    # Access to a running command's file-handles
    my $proc = spawn( @cmd );
    printf "pid %d\n", $proc->pid;

    while ( defined ( my $line = $proc->stdout->getline ) ) {
        $proc->stdin->print("thanks\n");
    }
    warn $proc->stderr->getlines;

    $proc->wait_child || warn $proc->status;

=head1 DESCRIPTION

B<Sys::Cmd> lets you run a system command and capture its output, or
spawn and interact with a process through its C<stdin>, C<stdout> and
C<stderr> handles. It offers a kind of templating for multiple calls to
the same command with pre-defined defaults.

Neither Perl's builtin external process functions or the plethora of
modules on CPAN fit my desire for:

=over

=item * Efficient process spawning

=item * Warn on error output

=item * Exception on failure

=item * Capture output, error and exit separately

=item * Sensible exit and signal values

=item * File handle access

=item * Automatic locale-aware handle encoding

=item * Template functions for repeated calls

=back

So this module aims for a small dependency footprint and predictable
behaviour. Command lookup is via L<File::Which>. Fast spawning is via
L<Proc::FastSpawn>.  It does not provide timeouts or special
integration with an event loop.

=head2 Command Path

All functions take a C<@cmd> list that specifies the command and its
arguments. The first element of C<@cmd> determines what/how things are
run:

=over

=item * If it has one or more path components (absolute or relative) it
is executed as is, with L<Proc::FastSpawn>.

=item * If it is a CODE reference (subroutine) then a fork is performed
before calling it in the child process. Unsupported on Win32.

=item * Everything else is looked up using L<File::Which> and the
result is executed with L<Proc::FastSpawn>.

=back

The remaining scalar elements of C<@cmd> are passed as arguments.

=head2 Configuration Options

A function's C<@cmd> list may include multiple C<\%opts> HASH
references. They are merged in the order given such that C<env> values
are combined, and other keys are replaced by later occurences

The following configuration items (key -> default) are common to all
B<Sys::Cmd> functions.

=over

=item dir -> $CWD

The working directory the command will be run in. Note that a relative
command path might not be valid if the current directory changes.

The current process changes directory while the child is spawned, then
the old directory is restored. Other threads and signal handlers in the
parent can observe the temporary change. If it cannot be restored,
C<spawn()> and C<run()> die.

=item encoding -> $Encode::Locale::ENCODING_LOCALE

A string value identifying the encoding that applies to input/output
file-handles, command arguments, and environment variables.  Defaults
to the 'locale' alias from L<Encode::Locale>.

=item env -> {}

A hashref containing key/values to be added to the current environment
at run-time. If a key has an undefined value then the key is removed
from the environment altogether.

C<%ENV> in the parent process is replaced with a modified copy while
the child is spawned, then restored. Other threads and signal handlers
in the parent can observe the temporary values.

=item input -> undef

A scalar (string), or ARRAY reference, which is fed to the command via
its standard input, which is then closed.  An empty value ('') or empty
list will close the command's standard input without printing. An
undefined value (the default) leaves the handle open.

Some commands close their standard input on startup, which causes a
SIGPIPE when trying to write to it, for which B<Sys::Cmd> will warn.

=back

=head2 One-Shot Functions

=over 4

=item run( @cmd, [\%opt ...] ) => $output | @output

Executes C<@cmd> and waits for the process to exit. Raises an exception
in the event of non-zero exit value, otherwise warns for any errors
received. In array context returns a list of lines instead of a scalar
string. C<%opt> accepts the following additional configuration keys:

=over

=item out -> \$scalar

A reference to a scalar which is populated with output. When given
C<run()> returns nothing.

=item err -> \$scalar

A reference to a scalar which is populated with error output. When
given C<run()> does not warn of errors.

=item exit -> \$scalar

A reference to a scalar which is populated with the exit value. When
given C<run()> does not raise an exception on a non-zero exit.

=back

=item spawn( @cmd, [\%opt ...] ) -> Sys::Cmd::Process

Return an object representing the process running according to C<@cmd>
and C<\%opts>. This is the core mechanism underlying C<run>.

You can interact with the process object via its C<cmdline()>,
C<stdin()>, C<stdout()>, C<stderr()>, C<is_alive()>, C<close()>,
C<wait_child()>, C<exit()>, C<signal()>, C<core()> attributes and
handles. See L<Sys::Cmd::Process> for details.

=back

=head2 Templates

Sometime you need to run multiple commands with the same environment,
working directory or arguments. The following "templating" mechanisms
are available to avoid repeating full configuration values and path
lookups.

=over

=item runsub( [ @cmd, \%opt ...] ) -> CODEref

Returns a subroutine reference representing a I<future> command to be
executed in the style of "run", with default arguments and options.

    use Sys::Cmd 'runsub';
    my $in_tmp = runsub({dir => '/tmp'});
    $in_tmp->('mkdir', 'this');
    $in_tmp->('ls', 'this');

When the ref is called, additional arguments and options are I<merged>:

    use Sys::Cmd 'runsub';
    my $git = runsub(
        'git',
        {
            env => {
                GIT_AUTHOR_NAME  => 'Geekette',
                GIT_AUTHOR_EMAIL => 'xyz@example.com',
            }
        }
    );

    my @list   = $git->( 'add', 'file.txt' );
    my $result = $git->( 'commit', 'HEAD',
        {
            env => {
                GIT_AUTHOR_NAME  => 'Override',
            }
        }
    ));

=item spawnsub( [ @cmd, \%opt ...] ) -> CODEref

Returns a subroutine reference representing a I<future> process to be
created in the style of "spawn", with default arguments and options.
When called, additional arguments and options are I<merged>.

    use Sys::Cmd 'spawnsub';
    my $cmd = spawnsub('command');
    my @kids;
    foreach my $i ( 0 .. 9 ) {
        $kids[$i] = $cmd->( 'arg', $i );
        $kids[$i]->stdin->print("Hello\n");
    }
    print $_->pid . ': ' . $_->stdout->getlines for @kids;
    $_->wait_child for @kids;

=back

=head2 Logging

B<Sys::Cmd> uses L<Log::Any> to announce process state changes. Use
your favourite adapater to see what it is doing:

    use Log::Any::Adapter ('Stderr');

=head1 ALTERNATIVES

=head2 Lower-level primitives

=over

=item Perl builtins (C<system>, C<qx//>, C<fork>+C<exec>, piped C<open>)

Enough for one-off commands. No separate stderr capture or default
error policy.

=item L<IPC::Open3>

Low-level stdin/stdout/stderr handles. You have to do your own exit
handling.

=item L<Proc::FastSpawn>, L<Proc::Fork>, L<IPC::Exe>

Spawning primitives. B<Sys::Cmd> builds on L<Proc::FastSpawn> rather
than competing with it.

=back

=head2 Similar scope

=over

=item L<System::Command>

Closest match to B<Sys::Cmd> as it has a common ancestor. Similar
process object and C<cwd>/C<env>/C<input> options, but only uses
fork+exec (and the multi-thousand-line L<IPC::Run> on Windows).

It does process groups and tracing, and keeps reaping safe when handles
outlive the object. Has no one-shot output collection or template
feature.

=back

=head2 One-shot capture

=over

=item L<IPC::Run3>, L<IPC::Cmd>

Capture stdin/stdout/stderr for a command that runs to completion.
L<IPC::Run3> spools through files to avoid blocking; it leaves C<$?> to
the caller. No interactive process handles.

=item L<Capture::Tiny>

Captures stdout/stderr around an arbitrary Perl block, including XS and
child processes. Not a process manager: no input, no interactive
handles.

=item L<IPC::System::Simple>

A safer C<system>/backticks replacement with good diagnostics. No
interactive handles and no separate stderr capture in C<capture()>.

=back

=head2 Richer process control

=over

=item L<IPC::Run>

Pumping, timeouts, pseudo-terminals and pipelines. Much larger API and
dependency surface.

=back

=head2 Different scope

=over

=item Event-loop modules

L<AnyEvent::Run>, L<AnyEvent::Util>, L<POE::Pipe::TwoWay> and other
event-loop process helpers integrate spawning with an event loop.
B<Sys::Cmd> is blocking.

=item Supervision and background processes

L<Child>, L<Proc::Background> and L<Forks::Super> manage process
lifecycles, pools or background jobs rather than direct command I/O.

=item Narrower helpers

L<Argv>, L<Command::Run>, L<IO::Pipe>, L<IPC::Capture>,
L<IPC::Command::Multiplex>, L<IPC::Open3::Simple>,
L<IPC::RunSession::Simple>, L<IPC::ShellCmd> and L<Spawn::Safe> cover
specific corners of the same space.

=back

=head1 SUPPORT

This distribution is managed via github:

    https://github.com/mlawren/p5-Sys-Cmd

This distribution follows the semantic versioning model:

    http://semver.org/

Code is tidied up on Git commit using githook-perltidy:

    http://github.com/mlawren/githook-perltidy

=head1 AUTHOR

Mark Lawrence E<lt>mark@rekudos.netE<gt>, based heavily on
L<Git::Repository::Command> by Philippe Bruhat (BooK).

=head1 COPYRIGHT AND LICENSE

Copyright 2011-2026 Mark Lawrence <mark@rekudos.net>

This program is free software; you can redistribute it and/or modify it
under the terms of the GNU General Public License as published by the
Free Software Foundation; either version 3 of the License, or (at your
option) any later version.

