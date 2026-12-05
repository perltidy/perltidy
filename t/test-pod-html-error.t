# Test that an error in Pod::Html, when it formats the pod for perltidy
# -html, is reported as an error.  Before, the die hook of perltidy tried to
# jump to a label with goto, which cannot leave a die hook, so perl stopped
# with "Can't find label ERROR_EXIT" and perltidy() died.
use strict;
use warnings;
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

if ( !eval { require Pod::Html; 1 } ) {
    plan skip_all => 'Pod::Html is not available';
}
plan tests => 4;

# Pod::Html dies when --podroot is not a directory
my $dir     = tempdir( CLEANUP => 1 );
my $missing = "$dir/missing";
my @argv    = ( '-npro', '-html', '-upf=Pod::Html', "-podroot=$missing" );

my $source = "my \$x=1;\n\n=head1 NAME\n\ntool - a tool\n\n=cut\n";
my $output;
my $stderr_string = q{};

# A die hook of the caller is not called for this error
my $hook_count = 0;
local $SIG{__DIE__} = sub {
    $hook_count++ if ( $_[0] =~ /changing to directory/ );
};

my $err = eval {
    Perl::Tidy::perltidy(
        argv        => \@argv,
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
    );
};
my $die = $@;
is( $die, q{}, 'perltidy() does not die' );
is( $err, 1,   'perltidy() returns an error' );
like(
    $stderr_string,
    qr/error in Pod::Html: .*changing to directory \Q$missing\E/,
    'error of Pod::Html reported'
);
is( $hook_count, 0, 'die hook of the caller not called' );
