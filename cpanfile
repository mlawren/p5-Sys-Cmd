#!perl

on configure => sub {
    requires 'ExtUtils::MakeMaker::CPANfile';
};

on runtime => sub {
    requires 'Carp'            => 0;
    requires 'Cwd'             => 0;
    requires 'Encode'          => 0;
    requires 'Encode::Locale'  => 0;
    requires 'Exporter::Tidy'  => 0;
    requires 'File::Spec'      => 0;
    requires 'File::Which'     => 0;
    requires 'IO::Handle'      => 0;
    requires 'IO::Select'      => 0;
    requires 'Log::Any'        => 0;
    requires 'POSIX'           => 0;
    requires 'Proc::FastSpawn' => 0;
};

on develop => sub {
    requires 'App::githook::perltidy' => 0;
    requires 'Class::Inline::Test'    => 0;
    requires 'Devel::Cover'           => 0;
    requires 'Test::Pod'              => 0;
    requires 'Test::Pod::Coverage'    => 0;
};

on test => sub {
    requires 'Data::Dumper'                  => 0;
    requires 'File::Temp'                    => 0;
    requires 'Test2::V0'                     => 0;
    requires 'Test2::Require::AuthorTesting' => 0;
    requires 'Test2::Require::Module'        => 0;
};
