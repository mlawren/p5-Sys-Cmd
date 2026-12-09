#!/usr/bin/env perl
use v5.18;
use warnings;

use lib 't/lib';

use File::Spec;
use File::Temp qw[];
use IO::Handle;
use Sys::Cmd;
use Sys::Cmd::TestUtil qw[fake_process project_root];
use Test2::V0;

use constant MSWin32 => $^O eq 'MSWin32';

subtest 'required arguments' => sub {
    like(
        dies { Sys::Cmd::Process->new },
        qr/required initial argument\(s\)/,
        'missing required arguments'
    );
    like(
        dies {
            Sys::Cmd::Process->new(
                cmd    => [],
                pid    => 7,
                stdin  => IO::Handle->new,
                stdout => IO::Handle->new,
                stderr => IO::Handle->new,
            );
        },
        qr/Missing cmd elements/,
        'empty cmd'
    );
    like(
        dies {
            Sys::Cmd::Process->new(
                cmd    => [undef],
                pid    => 7,
                stdin  => IO::Handle->new,
                stdout => IO::Handle->new,
                stderr => IO::Handle->new,
            );
        },
        qr/cmd array cannot contain undef elements/,
        'undef cmd element'
    );
    like(
        warning {
            my $proc = Sys::Cmd::Process->new(
                cmd    => ['fake'],
                pid    => 7,
                stdin  => IO::Handle->new,
                stdout => IO::Handle->new,
                stderr => IO::Handle->new,
                bogus  => 1,
            );
            $proc->_ret(0);
        },
        qr/unexpected argument 'bogus'/,
        'unknown argument warns'
    );
};

subtest 'invalid pid' => sub {
    for my $pid ( 0, -1, undef, 1.5, 'abc', '' ) {
        like(
            dies {
                Sys::Cmd::Process->new(
                    cmd    => ['fake'],
                    pid    => $pid,
                    stdin  => IO::Handle->new,
                    stdout => IO::Handle->new,
                    stderr => IO::Handle->new,
                );
            },
            qr/pid must be int>0/,
            'rejects pid: ' . ( defined $pid ? "'$pid'" : 'undef' )
        );
    }

    my $proc = Sys::Cmd::Process->new(
        cmd    => ['fake'],
        pid    => '7',
        stdin  => IO::Handle->new,
        stdout => IO::Handle->new,
        stderr => IO::Handle->new,
    );
    is( $proc->pid, 7, 'numeric pid accepted' );
    $proc->_ret(0);
};

subtest 'direct loading' => sub {
    my $program = <<'PERL';
use IO::Handle;
use Sys::Cmd::Process;
eval {
    Sys::Cmd::Process->new(
        cmd    => [],
        pid    => 7,
        stdin  => IO::Handle->new,
        stdout => IO::Handle->new,
        stderr => IO::Handle->new,
    );
};
print $@;
PERL

    open my $fh, '-|', $^X, '-I' . File::Spec->catdir( project_root(), 'lib' ),
      '-e', $program
      or die "open: $!";
    my $err = do { local $/; <$fh> };
    close $fh;

    like(
        $err,
        qr/Missing cmd elements/,
        'validation works when loaded directly'
    );
    unlike( $err, qr/Undefined subroutine/, 'no missing _croak' );
};

subtest 'attributes' => sub {
    my $proc = fake_process( cmd => [ 'perl', '-e' ], pid => 7 );

    isa_ok( $proc, 'Sys::Cmd::Process' );
    is( $proc->cmd,         [ 'perl', '-e' ], 'cmd' );
    is( [ $proc->cmdline ], [ 'perl', '-e' ], 'cmdline in list context' );
    is( $proc->cmdline,     'perl -e',        'cmdline in scalar context' );
    is( $proc->pid,         7,                'pid' );
    isa_ok( $proc->$_, ['IO::Handle'], "$_ handle" )
      for qw[stdin stdout stderr];
    is( $proc->status, 'Started', 'initial status' );
    $proc->status('Custom');
    is( $proc->status, 'Custom', 'status is writable' );

    for my $attr (qw[cmd pid stdin stdout stderr exit signal core]) {
        like( dies { $proc->$attr('changed') },
            qr/read-only/, "$attr is read-only" );
    }

    $proc->_ret(0);
};

subtest 'status values' => sub {
    my $proc = fake_process( pid => 7 );

    ok( !$proc->has__ret, 'no wait status yet' );
    ok( !$proc->has_exit, 'no cached exit yet' );
    like( dies { $proc->exit },   qr/before wait_child/, 'exit before wait' );
    like( dies { $proc->signal }, qr/before wait_child/, 'signal before wait' );
    like( dies { $proc->core },   qr/before wait_child/, 'core before wait' );
    like(
        dies { $proc->_ret(undef) },
        qr/must be defined/,
        '_ret requires a value'
    );
    $proc->_ret(0);

    my $clean = fake_process( pid => 7 );
    $clean->_ret(0);
    ok( $clean->has__ret, 'wait status set' );
    is( $clean->exit,   0, 'clean exit' );
    is( $clean->signal, 0, 'no signal' );
    is( $clean->core,   0, 'no core dump' );
    ok( $clean->wait_child, 'wait_child true for clean exit' );
    ok( $clean->wait_child, 'wait_child unchanged on second call' );

    my $failed = fake_process( pid => 7 );
    $failed->_ret( 3 << 8 );
    is( $failed->exit,   3, 'non-zero exit decoded' );
    is( $failed->signal, 0, 'no signal for normal exit' );
    ok( !$failed->wait_child, 'wait_child false for non-zero exit' );
    ok( !$failed->wait_child, 'wait_child unchanged on second call' );

    my $killed = fake_process( pid => 7 );
    $killed->_ret(9);
    is( $killed->exit,   0, 'exit is 0 when signalled' );
    is( $killed->signal, 9, 'signal decoded' );
    ok( !$killed->wait_child, 'wait_child false when signalled' );

    my $cored = fake_process( pid => 7 );
    $cored->_ret( ( 2 << 8 ) | 128 | 9 );
    is( $cored->exit,   2,   'exit decoded with core/signal bits set' );
    is( $cored->signal, 9,   'signal decoded with core bit set' );
    is( $cored->core,   128, 'core bit decoded' );
};

subtest 'unreapable child' => sub {
  SKIP: {
        skip 'waitpid semantics differ on Win32', 5 if MSWin32;

        my $proc = fake_process( pid => 999_999_999 );
        like(
            warning { $proc->wait_child },
            qr/Could not reap child process/,
            'waitpid mismatch warns'
        );
        ok( !$proc->wait_child, 'unreapable child returns false' );
        is( $proc->exit,   -1,  'unreapable child has failure exit' );
        is( $proc->signal, 127, 'unreapable child has failure signal' );
        like( $proc->status, qr/Killed/, 'unreapable child status' );
    }
};

subtest 'waitpid returns a different pid' => sub {
    my $program = <<'PERL';
BEGIN {
    package Sys::Cmd::Process;
    use subs 'waitpid';
    *waitpid = sub { return 42 };
}
use Sys::Cmd::TestUtil qw[fake_process];
my @warnings;
$SIG{__WARN__} = sub { push @warnings, $_[0] };
my $proc = fake_process( pid => 7 );
my $ok   = $proc->wait_child;
print 'result=', join( '|', $ok ? 1 : 0, $proc->exit, $proc->signal ), "\n";
print "warning=$warnings[0]";
PERL

    open my $fh, '-|', $^X,
      '-I' . File::Spec->catdir( project_root(), 'lib' ),
      '-I' . File::Spec->catdir( project_root(), 't', 'lib' ), '-e', $program
      or die "open: $!";
    my $out = do { local $/; <$fh> };
    close $fh;

    like( $out, qr/^result=0\|-1\|127$/m, 'mismatched waitpid returns false' );
    like( $out, qr/waitpid returned: 42/, 'mismatched waitpid warns' );
};

subtest 'waitpid interrupted by a signal' => sub {
    my $program = <<'PERL';
use Errno ();
BEGIN {
    package Sys::Cmd::Process;
    use subs 'waitpid';
    our $calls = 0;
    *waitpid = sub {
        if ( $calls++ == 0 ) {
            $! = Errno::EINTR;
            return -1;
        }
        $? = 0;
        return $_[0];
    };
}
use Sys::Cmd::TestUtil qw[fake_process];
my @warnings;
$SIG{__WARN__} = sub { push @warnings, $_[0] };
my $proc = fake_process( pid => 7 );
my $ok   = $proc->wait_child;
print 'result=', join( '|', $ok ? 1 : 0, $proc->exit,
    $Sys::Cmd::Process::calls, scalar @warnings ), "\n";
PERL

    open my $fh, '-|', $^X,
      '-I' . File::Spec->catdir( project_root(), 'lib' ),
      '-I' . File::Spec->catdir( project_root(), 't', 'lib' ), '-e', $program
      or die "open: $!";
    my $out = do { local $/; <$fh> };
    close $fh;

    is( $out, "result=1|0|2|0\n", 'EINTR wait is retried and succeeds' );
};

subtest 'is_alive after child reaped' => sub {
    my $proc = fake_process( pid => 7 );
    $proc->_ret(0);

    ok( !$proc->is_alive, 'reaped process is not alive' );
    is( $proc->exit, 0, 'reaped exit status is unchanged' );
};

subtest 'is_alive polls without blocking' => sub {
    my $program = <<'PERL';
BEGIN {
    package Sys::Cmd::Process;
    use subs 'waitpid';
    our $calls = 0;
    *waitpid = sub {
        $calls++;
        return 0 if $calls == 1;
        $? = 0;
        return $_[0];
    };
}
use Sys::Cmd::TestUtil qw[fake_process];
my $proc   = fake_process( pid => 7 );
my $alive1 = $proc->is_alive ? 1 : 0;
my $ret1   = $proc->has__ret ? 1 : 0;
my $alive2 = $proc->is_alive ? 1 : 0;
my $ret2   = $proc->has__ret ? 1 : 0;
my $alive3 = $proc->is_alive ? 1 : 0;
print join( '|',
    $alive1, $ret1, $alive2, $ret2, $alive3,
    $proc->exit, $proc->wait_child ? 1 : 0,
    $Sys::Cmd::Process::calls ), "\n";
PERL

    open my $fh, '-|', $^X,
      '-I' . File::Spec->catdir( project_root(), 'lib' ),
      '-I' . File::Spec->catdir( project_root(), 't', 'lib' ), '-e', $program
      or die "open: $!";
    my $out = do { local $/; <$fh> };
    close $fh;

    is( $out, "1|0|0|1|0|0|1|2\n",
        'liveness poll runs, reaps, then uses the cached status' );
};

subtest 'is_alive when child was reaped elsewhere' => sub {
    my $program = <<'PERL';
use Errno ();
BEGIN {
    package Sys::Cmd::Process;
    use subs 'waitpid';
    *waitpid = sub { $! = Errno::ECHILD; return -1 };
}
use Sys::Cmd::TestUtil qw[fake_process];
my @warnings;
local $SIG{__WARN__} = sub { push @warnings, $_[0] };
my $proc  = fake_process( pid => 7 );
my $alive = $proc->is_alive ? 1 : 0;
print join( '|', $alive, $proc->has__ret ? 1 : 0, scalar @warnings ), "\n";
PERL

    open my $fh, '-|', $^X,
      '-I' . File::Spec->catdir( project_root(), 'lib' ),
      '-I' . File::Spec->catdir( project_root(), 't', 'lib' ), '-e', $program
      or die "open: $!";
    my $out = do { local $/; <$fh> };
    close $fh;

    is( $out, "0|0|0\n", 'ECHILD is not alive, not cached, and not warned' );
};

subtest 'close' => sub {
    my $stderr = File::Temp->new;
    print {$stderr} "uncollected\n";
    seek( $stderr, 0, 0 );

    my $proc = fake_process( pid => 7, stderr => $stderr );
    $proc->_ret(0);
    like(
        warning { $proc->close },
        qr/uncollected stderr: uncollected/,
        'unread stderr warns on close'
    );
    ok( !$stderr->opened, 'stderr handle closed' );
};

done_testing();
