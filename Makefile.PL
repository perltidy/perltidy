use ExtUtils::MakeMaker;

#   Minimum version found by perlver:
#     ------------------------------------------
#   | file        | explicit | syntax | external |
#   | ------------------------------------------ |
#   | perltidy.pl | v5.8.1   | v5.8.0 | n/a      |
#   | ------------------------------------------ |
#   | Minimum explicit version : v5.8.1          |
#   | Minimum syntax version   : v5.8.0          |
#   | Minimum version of perl  : v5.8.1          |
#     ------------------------------------------
#   5.004 needed for IO::File
#   5.008 needed for wide characters
#   5.008001 needed for utf8::is_utf8
#   5.008001 needed for Scalar::Util::refaddr
#   But the minimum supported version is 5.10.1, the oldest version tested
#   (git #306).

WriteMakefile(
    NAME             => "Perl::Tidy",
    VERSION_FROM     => "lib/Perl/Tidy.pm",
    ABSTRACT         => 'indent and reformat perl scripts',
    LICENSE          => 'gpl_2',
    AUTHOR           => 'Steve Hancock <perltidy@perltidy.sourceforge.net>',
    MIN_PERL_VERSION => 5.010001,

    EXE_FILES  => ['bin/perltidy'],
    dist       => { COMPRESS => 'gzip', SUFFIX => 'gz' },
    META_MERGE => {
        'meta-spec' => { version => 2 },
        resources   => {
            repository => {
                type => 'git',
                url  => 'https://github.com/perltidy/perltidy.git',
                web  => 'https://github.com/perltidy/perltidy',
            },
            bugtracker => {
                "web" => "https://github.com/perltidy/perltidy/issues"
            },
        },
    },
);
