# Test that perltidy -html no longer uses Pod::Html: the parameters which
# were only passed to Pod::Html are accepted but ignored, both on the
# command line and in a configuration file, and selecting Pod::Html with
# --use-pod-formatter uses the default formatter, with a note in the log.
use strict;
use warnings;
use Cwd        ();
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

if (   !eval { require Pod::Simple::XHTML; 1 }
    && !eval { require Pod::Simple::HTML; 1 } )
{
    plan skip_all => 'Pod::Simple is not available';
}
plan tests => 15;

my $dir = tempdir( CLEANUP => 1 );

sub write_file {
    my ( $name, $text ) = @_;
    open( my $fh, '>', $name ) or die "cannot write '$name': $!\n";
    print {$fh} $text;
    close($fh) or die "cannot close '$name': $!\n";
    return;
} ## end sub write_file

sub read_file {
    my ($name) = @_;
    open( my $fh, '<', $name ) or die "cannot read '$name': $!\n";
    local $/ = undef;
    my $text = <$fh>;
    close($fh);
    return $text;
} ## end sub read_file

my $code = "my \$x=1;\n\n=head1 NAME\n\ntool - a tool\n\n=cut\n";
write_file( "$dir/a.pl", $code );

# Run perltidy -html in $dir, where Pod::Html wrote its cache by default,
# without a timestamp so that the html of two runs can be compared, and
# return the exit status, the error output and the html
sub run_perltidy {
    my ( $perltidyrc, @args ) = @_;
    my $stderr_string = q{};
    my $cwd           = Cwd::getcwd();
    chdir($dir) or die "cannot change to '$dir': $!\n";
    my $err = Perl::Tidy::perltidy(
        argv       => [ '-html', '-nts', @args, 'a.pl' ],
        perltidyrc => \$perltidyrc,
        stderr     => \$stderr_string,
    );
    chdir($cwd) or die "cannot change to '$cwd': $!\n";
    return ( $err, $stderr_string, read_file("$dir/a.pl.html") );
} ## end sub run_perltidy

my @pod_html_options = (
    "-cachedir=$dir/cache", '-htmlroot=/',
    '-libpods=perlfunc',    '-podpath=lib',
    "-podroot=$dir",        '-podflush',
    '-nopodbacklink',       '-podheader',
    '-no-podindex',         '-podquiet',
    '-nopodrecurse',        '-podverbose',
);

my ( $err, $stderr, $expect ) = run_perltidy(q{});
like( $expect, qr/a tool/, 'pod formatted' );

my $html;
( $err, $stderr, $html ) = run_perltidy( q{}, @pod_html_options );
ok( !$err, 'Pod::Html parameters on the command line: no error' );
is( $stderr, q{}, 'Pod::Html parameters on the command line: no warning' );
is( $html, $expect, 'Pod::Html parameters on the command line: ignored' );

# Values given as separate words are still taken as values, not files
( $err, $stderr, $html ) =
  run_perltidy( q{}, '-podroot', $dir, '-htmlroot', '/' );
ok( !$err, 'Pod::Html parameters with separate values: no error' );
is( $stderr, q{}, 'Pod::Html parameters with separate values: no warning' );
is( $html, $expect, 'Pod::Html parameters with separate values: ignored' );

my $perltidyrc = join q{}, map { "$_\n" } @pod_html_options;
( $err, $stderr, $html ) = run_perltidy($perltidyrc);
ok( !$err, 'Pod::Html parameters in a config file: no error' );
is( $stderr, q{}, 'Pod::Html parameters in a config file: no warning' );
is( $html, $expect, 'Pod::Html parameters in a config file: ignored' );

ok( !-e "$dir/pod2htmd.tmp" && !-e "$dir/cache", 'no Pod::Html cache' );

( $err, $stderr, $html ) = run_perltidy( q{}, '-upf=Pod::Html', '-log' );
ok( !$err, '-upf=Pod::Html: no error' );
is( $stderr, q{}, '-upf=Pod::Html: no warning' );
is( $html, $expect, '-upf=Pod::Html: default formatter used' );
like(
    read_file("$dir/a.pl.LOG"),
    qr/Pod::Html is no longer supported/,
    '-upf=Pod::Html: note in the log'
);
