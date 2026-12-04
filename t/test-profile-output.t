# Test that --outfile and --output-path, and file extensions containing a
# directory separator, are ignored with a warning in a configuration file:
# a .perltidyrc found in the current directory, which may come with code
# from someone else, must not decide where perltidy writes.  They still
# work on the command line.
use strict;
use warnings;
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

plan tests => 16;

my $dir = tempdir( CLEANUP => 1 );

open( my $fh, '>', "$dir/a.pl" ) or die "cannot write '$dir/a.pl': $!\n";
print {$fh} "my \$x=1;\n";
close($fh) or die "cannot close '$dir/a.pl': $!\n";

sub run_perltidy {
    my ( $perltidyrc, @args ) = @_;
    my $stderr_string = q{};
    my $err           = Perl::Tidy::perltidy(
        argv       => [ @args, "$dir/a.pl" ],
        perltidyrc => \$perltidyrc,
        stderr     => \$stderr_string,
    );
    return ( $err, $stderr_string );
}

# --outfile in a config file
my ( $err, $stderr ) = run_perltidy("-o=$dir/elsewhere.pl\n");
like(
    $stderr,
    qr/ignoring --outfile in config file/,
    '--outfile in a config file: warning'
);
ok( !-e "$dir/elsewhere.pl", '--outfile in a config file: ignored' );
ok( -f "$dir/a.pl.tdy",      '--outfile in a config file: default output' );
unlink("$dir/a.pl.tdy");

# --output-path in a config file
mkdir("$dir/out") or die "cannot create '$dir/out': $!\n";
( $err, $stderr ) = run_perltidy("--output-path=$dir/out\n");
like(
    $stderr,
    qr/ignoring --output-path in config file/,
    '--output-path in a config file: warning'
);
ok( !-e "$dir/out/a.pl.tdy", '--output-path in a config file: ignored' );
ok( -f "$dir/a.pl.tdy",      '--output-path in a config file: default output' );
unlink("$dir/a.pl.tdy");

# --output-file-extension with a directory separator in a config file
mkdir("$dir/a.pl_") or die "cannot create '$dir/a.pl_': $!\n";
( $err, $stderr ) = run_perltidy("-oext=_/../c.out\n");
like(
    $stderr,
    qr/ignoring --output-file-extension with a directory separator/,
    '--output-file-extension with a separator in a config file: warning'
);
ok( !-e "$dir/c.out",
    '--output-file-extension with a separator in a config file: ignored' );
ok( -f "$dir/a.pl.tdy",
    '--output-file-extension with a separator in a config file: default' );
unlink("$dir/a.pl.tdy");

# Other extensions still work in a config file
( $err, $stderr ) = run_perltidy("-oext=new\n");
ok(
    -f "$dir/a.pl.new" && $stderr eq q{},
    '--output-file-extension in a config file'
);

# All of them still work on the command line
( $err, $stderr ) = run_perltidy( q{}, "-o=$dir/b.out" );
ok( -f "$dir/b.out", '--outfile on the command line' );
( $err, $stderr ) = run_perltidy( q{}, "-opath=$dir/out" );
ok( -f "$dir/out/a.pl.tdy", '--output-path on the command line' );
( $err, $stderr ) = run_perltidy( q{}, '-oext=_/../d.out' );
ok( -f "$dir/d.out",
    '--output-file-extension with a separator on the command line' );

# A '/' in --backup-file-extension, which asks to delete the backup, is
# still accepted in a config file
( $err, $stderr ) = run_perltidy( "-bext=old/\n", '-b' );
is( $stderr, q{}, '--backup-file-extension with a / in a config file' );
ok( !-e "$dir/a.pl.old", '--backup-file-extension: backup deleted' );
open( $fh, '<', "$dir/a.pl" ) or die "cannot read '$dir/a.pl': $!\n";
my $text = do { local $/ = undef; <$fh> };
close($fh);
is( $text, "my \$x = 1;\n", '--backup-file-extension: file modified' );
