# Test that a hash key like $h{-e}, which perl reads as the string '-e',
# is kept on the line of its '{': if the '}' is on another line, perl reads
# '-e' as a file test.  A second run must not change the output either.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my @cases = (
    {
        name   => 'hash keys after a long name',
        params => ['-l=40'],
        source => <<'EOS',
my $value = $configuration_options_hash_with_a_long_name{-k} +
  $other_long_name_value_here{-e};
my @sizes =
  ( $statistics_of_each_file_ref->{-s}, @attributes_of_each_file_by_type{-d} );
EOS
        expect => <<'EOS',
my $value =
  $configuration_options_hash_with_a_long_name{-k}
  + $other_long_name_value_here{-e};
my @sizes = (
    $statistics_of_each_file_ref->{-s},
    @attributes_of_each_file_by_type{-d}
);
EOS
    },
);

plan tests => 2 * @cases;

sub tidy {
    my ( $source, @params ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', @params ],
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    return $output;
} ## end sub tidy

foreach my $case (@cases) {
    my @params = @{ $case->{params} };
    my $first  = tidy( $case->{source}, @params );
    my $second = tidy( $first,          @params );
    is( $first,  $case->{expect}, "$case->{name}: first run" );
    is( $second, $first,          "$case->{name}: second run" );
}
