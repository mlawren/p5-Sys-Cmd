#!/usr/bin/env perl
use v5.18;
use warnings;

use lib 't/lib';

use Cwd qw[cwd];
use File::Spec;
use Sys::Cmd           qw[spawn];
use Sys::Cmd::TestUtil qw[info_cmd temp_dir];
use Test2::V0;

use constant MSWin32 => $^O eq 'MSWin32';

my @info = info_cmd();

subtest 'process handles and status' => sub {
    my $proc = spawn(@info);

    isa_ok( $proc, 'Sys::Cmd::Process' );
    isa_ok( $proc->$_, ['IO::Handle'], "$_ handle" )
      for qw[stdin stdout stderr];
    is( [ $proc->cmdline ], \@info,             'cmdline as a list' );
    is( $proc->cmdline,     join( ' ', @info ), 'cmdline as a string' );
    is( $proc->pid,         $proc->pid,         'pid is defined' );
    ok( $proc->$_->opened, "$_ opened" ) for qw[stdin stdout stderr];
    is( $proc->status, 'Started', 'initial status' );

    like( join( '', $proc->stdout->getlines ), qr/\$info =/, 'stdout' );
    is( [ $proc->stderr->getlines ], [], 'stderr empty' );
    ok( $proc->stdin->close, 'stdin closes' );

    ok( $proc->wait_child, 'wait_child true for clean exit' );
    is( $proc->exit,   0, 'exit 0' );
    is( $proc->signal, 0, 'no signal' );
    is( $proc->core,   0, 'no core dump' );
    like( $proc->status, qr/^Terminated/, 'terminated status' );
};

subtest 'is_alive' => sub {
    my $proc = spawn( $^X, '-e', 'my $line = <STDIN>; exit 0' );

    ok( $proc->is_alive,  'alive while waiting for input' );
    ok( !$proc->has__ret, 'poll did not reap a running child' );

    $proc->stdin->close;

    my $deadline = time + 5;
    my $alive    = 1;
    while ( $alive && time < $deadline ) {
        select undef, undef, undef, 0.01;
        $alive = $proc->is_alive;
    }

    ok( !$alive,         'not alive after child exits' );
    ok( $proc->has__ret, 'poll reaped the child' );
    is( $proc->exit, 0, 'exit collected by poll' );
    ok( $proc->wait_child, 'wait_child uses collected status' );
};

subtest 'is_alive after external reap' => sub {
  SKIP: {
        skip 'waitpid semantics differ on Win32', 3 if MSWin32;

        my $proc = spawn( $^X, '-e', 'exit 0' );
        {
            local $?;
            waitpid $proc->pid, 0;
        }

        my @warnings;
        {
            local $SIG{__WARN__} = sub { push @warnings, $_[0] };
            ok( !$proc->is_alive, 'externally reaped child is not alive' );
        }
        ok( !$proc->has__ret, 'external reap did not set process state' );
        is( \@warnings, [], 'no warning when child was reaped elsewhere' );

        $proc->_ret(0);    # Keep DESTROY from trying to reap again
    }
};

subtest 'repeated wait_child' => sub {
    my $proc = spawn( $^X, '-e', 'exit 3' );

    ok( !$proc->wait_child, 'non-zero exit' );
    is( $proc->exit, 3, 'exit value' );
    ok( !$proc->wait_child, 'second call returns the same value' );
    like( $proc->status, qr/^Non-zero exit/, 'status unchanged' );
};

subtest 'coderef command' => sub {
  SKIP: {
        skip 'coderefs are not supported on Win32', 5 if MSWin32;

        my $proc = spawn(
            sub {
                while ( my $line = <STDIN> ) {
                    print STDOUT "echo: $line";
                }
                exit 3;
            }
        );

        $proc->stdin->print("hello\n");
        is( $proc->stdout->getline, "echo: hello\n", 'child echoed input' );
        ok( $proc->stdin->close, 'stdin closed' );
        ok( !$proc->wait_child,  'non-zero exit' );
        is( $proc->exit, 3, 'exit value' );
        like( $proc->status, qr/Non-zero/, 'status' );
    }
};

subtest 'signal termination' => sub {
  SKIP: {
        skip 'signals do not work on Win32', 4 if MSWin32;

        my $proc = spawn( $^X, '-e', 'sleep 10' );
        kill 9, $proc->pid;

        ok( !$proc->wait_child, 'wait_child false' );
        is( $proc->exit,   0, 'exit is zero when signalled' );
        is( $proc->signal, 9, 'signal 9' );
        like( $proc->status, qr/Killed/, 'killed status' );
    }
};

subtest 'cwd save and restore' => sub {
    my $before = cwd();
    my $dir    = temp_dir();

    my $proc = spawn( @info, { dir => $dir } );
    ok( $proc, 'spawn with dir succeeds' );
    is( cwd(), $before, 'cwd restored after spawn' );

    $proc->close;
    $proc->wait_child;
};

subtest 'getcwd failure' => sub {
    my $before = cwd();
    local *Sys::Cmd::getcwd = sub { undef };

    my $proc = eval { spawn( @info, { dir => temp_dir() } ) };
    ok( !$proc, 'spawn fails when getcwd fails' );
    like( $@, qr/^getcwd:/, 'getcwd error' );
    is( cwd(), $before, 'cwd unchanged' );
};

subtest 'cwd restore failure' => sub {
    my $before  = cwd();
    my $missing = File::Spec->catdir( temp_dir(), 'missing' );
    local *Sys::Cmd::getcwd = sub { $missing };

    my $proc = eval { spawn( @info, { dir => $before } ) };
    ok( !$proc, 'spawn fails when cwd restore fails' );
    like( $@, qr/^chdir \Q$missing\E: /, 'restore error' );
    is( cwd(), $before, 'cwd unchanged' );
};

done_testing();
