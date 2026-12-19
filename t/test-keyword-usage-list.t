# Test two problems of the word lists of --dump-keyword-usage-list (-dkul)
# and --warn-keyword-list (-wkl):
#  - a function name with a module path, such as File::Basename::fileparse,
#    was rejected, although the manual documents this form;
#  - a hash key such as $h{system} was counted as an occurrence of the
#    keyword or function of the same name.
# The test uses -wkl, which writes to the error file.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 2;

sub get_report {
    my ( $source, @args ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', @args ],
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );

    # Keep the lines of the report
    if ( !defined($errorfile_string) ) { $errorfile_string = q{} }
    my @lines = grep { /^[\w:]+,\d+,\d+,\d+$/ } split /\n/, $errorfile_string;
    return join( q{}, map { "$_\n" } @lines );
}

my $source = <<'EOS';
use File::Basename;
my $name = fileparse($0);
my $base = File::Basename::fileparse($0);
my %opt  = ( system => 1, qx => 2 );
my $s    = $opt{system} + $opt{-system} + $opt->{ qx } + $opt{fileparse};
system("true");
my $out = qx{true};
EOS

my $expect = <<'EOS';
File::Basename::fileparse,1,3,3
EOS

is( get_report( $source, '-wkl=File::Basename::fileparse' ),
    $expect, '-wkl: module path' );

$expect = <<'EOS';
fileparse,1,2,2
File::Basename::fileparse,1,3,3
system,1,6,6
qx,1,7,7
EOS

is( get_report( $source, '-wkl=system,qx,fileparse' ),
    $expect, '-wkl: hash keys are not counted' );
